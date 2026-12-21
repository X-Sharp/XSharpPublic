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

    /// <summary>The bridge for the FoxPro and XBase++ forms (XSharp.g4 foxsource, foxclass, fox statements, foxdll, xppclass, xppmethod).</summary>
    internal sealed partial class ContextBridge
    {
        private bool IsFox => _options.Dialect == XSharpDialect.FoxPro;

        private bool IsXpp => _options.Dialect == XSharpDialect.XPP;

        // ---------------------------------------------------------------- FoxPro: start rule

        /// <summary>
        /// XSharp.g4 <c>foxsource: (Vars+=filewidevar)* StmtBlk=statementBlock (Entities+=entity)* EOF</c>: the leading file-wide
        /// declarations, the main program (an empty statement block when there is none), then the entities.
        /// </summary>
        private XSharpParserRuleContext FoxSource(CompilationUnitSyntax unit)
        {
            var src = Enter<XP.FoxsourceContext>(null);
            var members = unit.Members;
            int i = 0;
            for (; i < members.Count; i++)
            {
                XP.FilewidevarContext fw;
                if (members[i] is FoxFileWideVariableDeclarationSyntax ffw)
                {
                    fw = FoxFileWideVar(src, ffw);
                }
                else if (members[i] is FileWideVariableDeclarationSyntax w)
                {
                    fw = FileWideVar(src, w);
                }
                else
                {
                    break;
                }
                src._filewidevar = fw;
                src._Vars.Add(fw);
            }
            if (i < members.Count && members[i] is FoxMainProgramSyntax main)
            {
                // the transformation makes the main program a function: its member has no declaration in the new tree
                _inFoxMainProgram = true;
                try
                {
                    src.StmtBlk = StatementBlock(src, main.Body);
                }
                finally
                {
                    _inFoxMainProgram = false;
                }
                i++;
            }
            else
            {
                src.StmtBlk = Exit(Enter<XP.StatementBlockContext>(src));
            }
            for (; i < members.Count; i++)
            {
                var member = members[i];
                Unit(src, member!, () => Entity(src, member!), entity =>
                {
                    src._entity = entity;
                    src._Entities.Add(entity);
                }, member: false);
            }
            if (_pos != _tokens.Count)
            {
                throw new NotBridgedException("foxsource", "tokens left after the last entity at ordinal " + _pos);
            }
            src.AddChild(_eof);
            src.stop = _eof;
            return src;
        }

        /// <summary>XSharp.g4 <c>{IsFox}? Token=PUBLIC FoxVars+=foxmemvar[$Token] (COMMA FoxVars+=foxmemvar[$Token])* end=eos</c> (filewidevar).</summary>
        private XP.FilewidevarContext FoxFileWideVar(ParserRuleContext parent, FoxFileWideVariableDeclarationSyntax f)
        {
            if (TypeOf(f.Keyword) != XSharpLexer.PUBLIC)
            {
                throw Gap("filewidevar", "FoxPro keyword other than PUBLIC");
            }
            var ctx = Origin(Enter<XP.FilewidevarContext>(parent), f, _pos);
            ctx.Token = Match(ctx, f.Keyword);
            var vars = f.Variables;
            for (int i = 0; i < vars.Count; i++)
            {
                if (i > 0)
                {
                    Match(ctx, vars.GetSeparator(i - 1));
                }
                var v = FoxMemvar(ctx, vars[i]!, ctx.Token);
                ctx._foxmemvar = v;
                ctx._FoxVars.Add(v);
            }
            ctx.end = ChildEos(ctx, f.Eos);
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>foxmemvar[IToken T]: (Amp=AMP)? Id=varidentifierName (Op=assignoperator Expression=expression)? XT=foxtypedecl?</c>.</summary>
        private XP.FoxmemvarContext FoxMemvar(ParserRuleContext parent, FoxMemvarSyntax v, IToken t)
        {
            // the varidentifierName is registered under the node with the role Name
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.FoxmemvarContext>(parent), v, at), v, at);
            ctx.T = t;
            ctx.Amp = MatchOpt(ctx, v.AmpToken);
            ctx.Id = Child(VaridentifierName(ctx, v.MKeyword, v.MDotToken, v.Identifier), v, at, XsRole.Name);
            if (Present(v.AssignToken))
            {
                ctx.Op = AssignOperator(ctx, v.AssignToken);
                ctx.Expression = ChildExpr(ctx, v.Initializer!);
            }
            if (v.TypeDecl != null)
            {
                ctx.XT = FoxTypeDecl(ctx, v.TypeDecl);
            }
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>foxtypedecl: As=AS Type=datatype foxclasslib?</c>; <c>foxclasslib: Of=OF ClassLib=identifierName</c>.</summary>
        private XP.FoxtypedeclContext FoxTypeDecl(ParserRuleContext parent, FoxTypeDeclSyntax d)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.FoxtypedeclContext>(parent), d, at), d, at);
            ctx.As = Match(ctx, d.AsKeyword);
            ctx.Type = ChildDatatype(ctx, d.Type);
            if (Present(d.OfKeyword))
            {
                FoxClassLib(ctx, d.OfKeyword, d.ClassLib);
            }
            return Exit(ctx);
        }

        private XP.FoxclasslibContext FoxClassLib(ParserRuleContext parent, XsGreenToken? of, XsGreenToken? lib)
        {
            var ctx = Enter<XP.FoxclasslibContext>(parent);
            ctx.Of = Match(ctx, of);
            ctx.ClassLib = IdentifierName(ctx, lib);
            return Exit(ctx);
        }

        // ---------------------------------------------------------------- FoxPro: statements

        /// <summary>XSharp.g4 <c>foxlparameters: T=LPARAMETERS LParameters+=foxlparameter[$T] (COMMA ...)* end=eos</c>; <c>foxlparameter[IToken T]: Name=varidentifierName XT=foxtypedecl?</c>.</summary>
        private XP.StatementContext FoxLParameters(ParserRuleContext parent, FoxLParametersStatementSyntax s)
        {
            int at = _pos;
            var stmt = Origin(Enter<XP.FoxlparametersStmtContext>(parent), s, at);
            var ctx = Child(Origin(Enter<XP.FoxlparametersContext>(stmt), s, at), s, at, XsRole.Declaration);
            ctx.T = Match(ctx, s.Keyword);
            var ps = s.Parameters;
            for (int i = 0; i < ps.Count; i++)
            {
                if (i > 0)
                {
                    Match(ctx, ps.GetSeparator(i - 1));
                }
                var p = ps[i];
                if (Present(p!.AmpToken) || Present(p.AssignToken))
                {
                    throw Gap("foxlparameter", "form");
                }
                int pAt = _pos;
                var lp = Child(Origin(Enter<XP.FoxlparameterContext>(ctx), p, pAt), p, pAt);
                lp.T = ctx.T;
                lp.Name = Child(VaridentifierName(lp, p.MKeyword, p.MDotToken, p.Identifier), p, pAt, XsRole.Name);
                if (p.TypeDecl != null)
                {
                    lp.XT = FoxTypeDecl(lp, p.TypeDecl);
                }
                Exit(lp);
                ctx._foxlparameter = lp;
                ctx._LParameters.Add(lp);
            }
            ctx.end = ChildEos(ctx, s.Eos);
            stmt.Decl = Exit(ctx);
            return Exit(stmt);
        }

        /// <summary>XSharp.g4 <c>foxmemvardecl: T=(MEMVAR|PARAMETERS|PRIVATE|PUBLIC) FoxVars+=foxmemvar[$T] (COMMA ...)* end=eos</c>.</summary>
        private XP.StatementContext FoxMemvarDecl(ParserRuleContext parent, FoxMemvarDeclarationStatementSyntax s)
        {
            int at = _pos;
            var stmt = Origin(Enter<XP.FoxmemvardeclStmtContext>(parent), s, at);
            var ctx = Child(Origin(Enter<XP.FoxmemvardeclContext>(stmt), s, at), s, at, XsRole.Declaration);
            ctx.T = Match(ctx, s.Keyword);
            var vs = s.Variables;
            for (int i = 0; i < vs.Count; i++)
            {
                if (i > 0)
                {
                    Match(ctx, vs.GetSeparator(i - 1));
                }
                var v = FoxMemvar(ctx, vs[i]!, ctx.T);
                ctx._foxmemvar = v;
                ctx._FoxVars.Add(v);
            }
            ctx.end = ChildEos(ctx, s.Eos);
            stmt.Decl = Exit(ctx);
            return Exit(stmt);
        }

        /// <summary>
        /// XSharp.g4 <c>foxdimvardecl: T=(DIMENSION|DECLARE) DimVars+=foxdimvar[$T] (COMMA ...)* end=eos | T=PUBLIC (ARRAY)? ... | T=LOCAL ARRAY ...</c>;
        /// <c>foxdimvar[IToken T]: (Amp=AMP)? Id=varidentifierName (LBRKT Dims+=expression (COMMA ...)* RBRKT | LPAREN ... RPAREN) XT=foxtypedecl?
        /// | Expr=expression (...) XT=foxtypedecl?</c>.
        /// </summary>
        private XP.StatementContext FoxDimension(ParserRuleContext parent, FoxDimensionStatementSyntax s)
        {
            int at = _pos;
            var stmt = Origin(Enter<XP.FoxdimvardeclStmtContext>(parent), s, at);
            var ctx = Child(Origin(Enter<XP.FoxdimvardeclContext>(stmt), s, at), s, at, XsRole.Declaration);
            ctx.T = Match(ctx, s.Keyword);
            MatchOpt(ctx, s.ArrayKeyword);
            var vs = s.Variables;
            for (int i = 0; i < vs.Count; i++)
            {
                if (i > 0)
                {
                    Match(ctx, vs.GetSeparator(i - 1));
                }
                var v = vs[i];
                int vAt = _pos;
                var dv = Child(Origin(Enter<XP.FoxdimvarContext>(ctx), v!, vAt), v!, vAt);
                dv.T = ctx.T;
                if (v!.Expression != null)
                {
                    dv.Expr = ChildExpr(dv, v.Expression);
                }
                else
                {
                    dv.Amp = MatchOpt(dv, v.AmpToken);
                    dv.Id = Child(VaridentifierName(dv, v.MKeyword, v.MDotToken, v.Identifier), v, vAt, XsRole.Name);
                }
                Match(dv, v.OpenToken);
                var dims = v.Dimensions;
                for (int j = 0; j < dims.Count; j++)
                {
                    if (j > 0)
                    {
                        Match(dv, dims.GetSeparator(j - 1));
                    }
                    if (dims[j]!.Expression == null)
                    {
                        throw Gap("foxdimvar", "empty dimension");
                    }
                    var e = ChildExpr(dv, dims[j]!.Expression!);
                    dv._expression = e;
                    dv._Dims.Add(e);
                }
                Match(dv, v.CloseToken);
                if (v.TypeDecl != null)
                {
                    dv.XT = FoxTypeDecl(dv, v.TypeDecl);
                }
                Exit(dv);
                ctx._foxdimvar = dv;
                ctx._DimVars.Add(dv);
            }
            ctx.end = ChildEos(ctx, s.Eos);
            stmt.Decl = Exit(ctx);
            return Exit(stmt);
        }

        /// <summary>XSharp.g4 <c>Eq=EQ Exprs+=expression end=eos #foxexpressionStmt</c>.</summary>
        private XP.StatementContext FoxExpressionStmt(ParserRuleContext parent, FoxExpressionStatementSyntax s)
        {
            var ctx = Origin(Enter<XP.FoxexpressionStmtContext>(parent), s, _pos);
            ctx.Eq = Match(ctx, s.EqualsToken);
            var e = ChildExpr(ctx, s.Expression);
            ctx._expression = e;
            ctx._Exprs.Add(e);
            ctx.end = ChildEos(ctx, s.Eos);
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>B=(BACKSLASH | BACKBACKSLASH) String=TEXT_STRING_CONST end=EOS #foxtextoutStmt</c>.</summary>
        private XP.StatementContext FoxTextOut(ParserRuleContext parent, FoxTextOutStatementSyntax s)
        {
            var ctx = Origin(Enter<XP.FoxtextoutStmtContext>(parent), s, _pos);
            ctx.B = Match(ctx, s.BackslashToken);
            ctx.String = Match(ctx, s.Text);
            ctx.end = Match(ctx, s.Eos);
            return Exit(ctx);
        }

        // ---------------------------------------------------------------- FoxPro: DEFINE CLASS, DECLARE

        /// <summary>
        /// XSharp.g4 <c>foxclass: (Attributes)? D=DEFINE (Modifiers=classModifiers)? CLASS (Namespace=nameDot)? Id=identifier TypeParameters?
        /// (AS BaseType=datatype)? foxclasslib? (ConstraintsClauses+=...)* (OLEPUBLIC)? e=eos (Members+=foxclassmember)* (ENDDEFINE | END DEFINE) eos</c>.
        /// </summary>
        private void FoxClass(ParserRuleContext parent, FoxClassDeclarationSyntax c)
        {
            if (!Present(c.EndKeyword))
            {
                throw Gap("foxclass", "no ENDDEFINE");
            }
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.FoxclassContext>(parent), c, at), c, at);
            ctx.Attributes = Attributes(ctx, c.AttributeLists);
            ctx.D = Match(ctx, c.DefineKeyword);
            ctx.Modifiers = TypeModifiers(ctx, c, c.Modifiers, at);
            Match(ctx, c.ClassKeyword);
            ctx.Namespace = TypeNamePrefix(ctx, c.NamePrefix, c.NamePrefixDot);
            ctx.Id = ChildIdentifier(ctx, c.Identifier);
            if (c.TypeParameterList != null)
            {
                ctx.TypeParameters = TypeParameters(ctx, c.TypeParameterList);
            }
            if (Present(c.AsKeyword))
            {
                Match(ctx, c.AsKeyword);
                ctx.BaseType = ChildDatatype(ctx, c.BaseType!);
            }
            if (Present(c.OfKeyword))
            {
                FoxClassLib(ctx, c.OfKeyword, c.ClassLib);
            }
            ConstraintClauses(ctx, c.ConstraintClauses, ctx._ConstraintsClauses, x => ctx._typeparameterconstraintsclause = x);
            MatchOpt(ctx, c.OlePublicKeyword);
            ctx.e = ChildEos(ctx, c.Eos);
            foreach (var member in c.Members)
            {
                // the foxclassmember is registered by its declaration (role Member): a class lowered from the new tree reads its members from there
                Unit(ctx, member, () =>
                {
                    int memberAt = _pos;
                    return Child(FoxClassMember(ctx, member), member, memberAt, XsRole.Member);
                }, m =>
                {
                    ctx._foxclassmember = m;
                    ctx._Members.Add(m);
                }, (p, e) => new NotBridgedFoxMember(p, e.Kind, e.Reason));
            }
            Match(ctx, c.EndKeyword);
            MatchOpt(ctx, c.EndDefineKeyword);
            Eos(ctx, c.EndEos);
            Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>foxclassmember</c>.</summary>
        private XP.FoxclassmemberContext FoxClassMember(ParserRuleContext parent, MemberDeclarationSyntax member)
        {
            switch (member)
            {
                case FoxClassVarsSyntax v:
                    {
                        // foxclassvars: (Attributes)? (Modifiers=classvarModifiers)? (Fld=FIELD)? Vars+=identifier (COMMA Vars+=identifier)* (AS DataType=datatype)? end=eos
                        // the foxclassvars is registered under the node (role Node) of the foxclsvars
                        int at = _pos;
                        var ctx = Origin(Enter<XP.FoxclsvarsContext>(parent), v, at);
                        var m = Child(Origin(Enter<XP.FoxclassvarsContext>(ctx), v, at), v, at);
                        m.Attributes = Attributes(m, v.AttributeLists);
                        if (v.Modifiers.Count > 0)
                        {
                            m.Modifiers = Child(Origin(TokenSet<XP.ClassvarModifiersContext>(m, v.Modifiers), v, at), v, at, XsRole.Modifiers);
                        }
                        m.Fld = MatchOpt(m, v.FieldKeyword);
                        var ids = v.Identifiers;
                        for (int i = 0; i < ids.Count; i++)
                        {
                            if (i > 0)
                            {
                                Match(m, ids.GetSeparator(i - 1));
                            }
                            var id = ChildIdentifier(m, ids[i]!.Identifier);
                            m._identifier = id;
                            m._Vars.Add(id);
                        }
                        if (Present(v.AsKeyword))
                        {
                            Match(m, v.AsKeyword);
                            m.DataType = ChildDatatype(m, v.Type!);
                        }
                        m.end = ChildEos(m, v.Eos);
                        ctx.Member = Exit(m);
                        return Exit(ctx);
                    }
                case FoxFieldSyntax f:
                    {
                        // foxfield: (Attributes)? (Modifiers=classvarModifiers)? (Fld=FIELD)? Initializer=foxfieldinitializer (AS DataType=datatype)? end=eos
                        int at = _pos;
                        var ctx = Origin(Enter<XP.FoxclsfieldContext>(parent), f, at);
                        var m = Child(Origin(Enter<XP.FoxfieldContext>(ctx), f, at), f, at);
                        m.Attributes = Attributes(m, f.AttributeLists);
                        if (f.Modifiers.Count > 0)
                        {
                            m.Modifiers = Child(Origin(TokenSet<XP.ClassvarModifiersContext>(m, f.Modifiers), f, at), f, at, XsRole.Modifiers);
                        }
                        m.Fld = MatchOpt(m, f.FieldKeyword);
                        m.Initializer = FoxFieldInitializer(m, f.Initializer);
                        if (Present(f.AsKeyword))
                        {
                            Match(m, f.AsKeyword);
                            m.DataType = ChildDatatype(m, f.Type!);
                        }
                        m.end = ChildEos(m, f.Eos);
                        ctx.Member = Exit(m);
                        return Exit(ctx);
                    }
                case FoxMethodSyntax fm:
                    {
                        // the foxmethod is registered under the node (role Node) of the foxclsmethod
                        int at = _pos;
                        var ctx = Origin(Enter<XP.FoxclsmethodContext>(parent), fm, at);
                        ctx.Member = FoxMethod(ctx, fm);
                        return Exit(ctx);
                    }
                case FoxImplementsSyntax fi:
                    {
                        // foximplementsclause: IMPLEMENTS Type=datatype (Excl=EXCLUDE)? (IN Library=expression)? end=eos
                        int at = _pos;
                        var ctx = Origin(Enter<XP.FoximplementsContext>(parent), fi, at);
                        var m = Child(Origin(Enter<XP.FoximplementsclauseContext>(ctx), fi, at), fi, at);
                        Match(m, fi.ImplementsKeyword);
                        m.Type = ChildDatatype(m, fi.Type);
                        m.Excl = MatchOpt(m, fi.ExcludeKeyword);
                        if (Present(fi.InKeyword))
                        {
                            Match(m, fi.InKeyword);
                            m.Library = ChildExpr(m, fi.Library!);
                        }
                        m.end = ChildEos(m, fi.Eos);
                        ctx.Member = Exit(m);
                        return Exit(ctx);
                    }
                case FoxAddObjectSyntax ao:
                    {
                        // foxaddobjectclause: (Attributes)? ADD OBJECT (Modifiers=classvarModifiers)? Id=identifier AS Type=datatype (NoInit=NOINIT)?
                        //   (W=WITH FieldsInits+=foxfieldinitializer (COMMA FieldsInits+=foxfieldinitializer)*)? end=eos
                        int at = _pos;
                        var ctx = Origin(Enter<XP.FoxaddobjectContext>(parent), ao, at);
                        var m = Child(Origin(Enter<XP.FoxaddobjectclauseContext>(ctx), ao, at), ao, at);
                        m.Attributes = Attributes(m, ao.AttributeLists);
                        Match(m, ao.AddKeyword);
                        Match(m, ao.ObjectKeyword);
                        if (ao.Modifiers.Count > 0)
                        {
                            m.Modifiers = Child(Origin(TokenSet<XP.ClassvarModifiersContext>(m, ao.Modifiers), ao, at), ao, at, XsRole.Modifiers);
                        }
                        m.Id = ChildIdentifier(m, ao.Identifier);
                        Match(m, ao.AsKeyword);
                        m.Type = ChildDatatype(m, ao.Type);
                        m.NoInit = MatchOpt(m, ao.NoInitKeyword);
                        if (Present(ao.WithKeyword))
                        {
                            m.W = Match(m, ao.WithKeyword);
                            var inits = ao.Initializers;
                            for (int i = 0; i < inits.Count; i++)
                            {
                                if (i > 0)
                                {
                                    Match(m, inits.GetSeparator(i - 1));
                                }
                                var fi2 = FoxFieldInitializer(m, inits[i]!);
                                m._foxfieldinitializer = fi2;
                                m._FieldsInits.Add(fi2);
                            }
                        }
                        m.end = ChildEos(m, ao.Eos);
                        ctx.Member = Exit(m);
                        return Exit(ctx);
                    }
                case FoxPemComAttribSyntax pc:
                    {
                        // foxpemcomattrib: DIMENSION Id=identifier (LBRKT|LPAREN) expression (COMMA expression)? (RBRKT|RPAREN) end=eos
                        //   | Id=identifier LBRKT expression RBRKT assignoperator expression end=eos
                        var ctx = Enter<XP.FoxpemcomContext>(parent);
                        var m = Enter<XP.FoxpemcomattribContext>(ctx);
                        MatchOpt(m, pc.DimensionKeyword);
                        m.Id = Identifier(m, pc.Identifier);
                        Match(m, pc.Open);
                        var es = pc.Expressions;
                        for (int i = 0; i < es.Count; i++)
                        {
                            if (i > 0)
                            {
                                Match(m, es.GetSeparator(i - 1));
                            }
                            Expr(m, es[i]!);
                        }
                        Match(m, pc.Close);
                        if (Present(pc.Operator))
                        {
                            AssignOperator(m, pc.Operator);
                            Expr(m, pc.Value!);
                        }
                        m.end = Eos(m, pc.Eos);
                        ctx.Member = Exit(m);
                        return Exit(ctx);
                    }
                case ConstructorDeclarationSyntax c:
                    {
                        var ctx = Enter<XP.FoxclsctorContext>(parent);
                        ctx.Member = Constructor(ctx, c);
                        return Exit(ctx);
                    }
                case DestructorDeclarationSyntax d:
                    {
                        var ctx = Enter<XP.FoxclsdtorContext>(parent);
                        ctx.Member = Destructor(ctx, d);
                        return Exit(ctx);
                    }
                default:
                    throw Gap(member, "FoxPro class member");
            }
        }

        /// <summary>XSharp.g4 <c>foxfieldinitializer: Name=name assignoperator Expr=expression</c>.</summary>
        private XP.FoxfieldinitializerContext FoxFieldInitializer(ParserRuleContext parent, FoxFieldInitializerSyntax f)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.FoxfieldinitializerContext>(parent), f, at), f, at);
            // registered by Name itself (role Name)
            ctx.Name = Name(ctx, f.Name);
            AssignOperator(ctx, f.Operator);
            ctx.Expr = ChildExpr(ctx, f.Value);
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>foxmethod: (Attributes)? (Modifiers=memberModifiers)? T=funcproctype Sig=signature (HelpString=HELPSTRING HelpText=expression)?
        /// (ThisAccess=THISACCESS LPAREN MemberId=identifier RPAREN)? end=eos StmtBlk=statementBlock ((T1=(ENDFUNC|ENDPROC) | (END T2=funcproctype)) EOS)?</c>.
        /// </summary>
        private XP.FoxmethodContext FoxMethod(ParserRuleContext parent, FoxMethodSyntax m)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.FoxmethodContext>(parent), m, at), m, at);
            ctx.Attributes = Attributes(ctx, m.AttributeLists);
            if (m.Modifiers.Count > 0)
            {
                ctx.Modifiers = Child(Origin(TokenSet<XP.MemberModifiersContext>(ctx, m.Modifiers), m, at), m, at, XsRole.Modifiers);
            }
            var ft = Enter<XP.FuncproctypeContext>(ctx);
            ft.Token = Match(ft, m.Keyword);
            ctx.T = Exit(ft);
            ctx.Sig = Child(Origin(Signature(ctx, m.Identifier, m.TypeParameterList, m.ParameterList, m.AsKeyword, m.ReturnType, m.ConstraintClauses, m.CallingConvention, m.ExpressionBody),
                m, at), m, at, XsRole.Signature);
            if (ctx.Sig.CallingConvention != null)
            {
                Origin(ctx.Sig.CallingConvention, m, at);
            }
            if (Present(m.HelpStringKeyword))
            {
                ctx.HelpString = Match(ctx, m.HelpStringKeyword);
                ctx.HelpText = ChildExpr(ctx, m.HelpText!);
            }
            if (Present(m.ThisAccessKeyword))
            {
                ctx.ThisAccess = Match(ctx, m.ThisAccessKeyword);
                Match(ctx, m.ThisAccessOpen);
                ctx.MemberId = ChildIdentifier(ctx, m.ThisAccessId);
                Match(ctx, m.ThisAccessClose);
            }
            ctx.end = ChildEos(ctx, m.Eos);
            ctx.StmtBlk = ChildBlock(ctx, m.Body);
            if (Present(m.EndKeyword))
            {
                if (Present(m.EndKind))
                {
                    Match(ctx, m.EndKeyword);
                    var t2 = Enter<XP.FuncproctypeContext>(ctx);
                    t2.Token = Match(t2, m.EndKind);
                    ctx.T2 = Exit(t2);
                }
                else
                {
                    ctx.T1 = Match(ctx, m.EndKeyword);
                }
                Match(ctx, m.EndEos);
            }
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>foxdll: (Attributes)? (Modifiers=funcprocModifiers)? DECLARE (Type=datatype)? Id=identifier IN Dll=identifier
        /// (DOT Extension=identifierString)? (AS Alias=identifier)? (Params+=foxdllparam (COMMA Params+=foxdllparam)*)? EOS</c>;
        /// <c>foxdllparam: (Attributes)? Type=datatype (Address=ADDROF)? (Name=identifier)?</c>.
        /// </summary>
        private void FoxDll(ParserRuleContext parent, FoxDllDeclarationSyntax d)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.FoxdllContext>(parent), d, at), d, at);
            ctx.Attributes = Attributes(ctx, d.AttributeLists);
            if (d.Modifiers.Count > 0)
            {
                ctx.Modifiers = Child(Origin(TokenSet<XP.FuncprocModifiersContext>(ctx, d.Modifiers), d, at), d, at, XsRole.Modifiers);
            }
            Match(ctx, d.DeclareKeyword);
            if (d.ReturnType != null)
            {
                ctx.Type = ChildDatatype(ctx, d.ReturnType);
            }
            ctx.Id = ChildIdentifier(ctx, d.Identifier);
            Match(ctx, d.InKeyword);
            ctx.Dll = ChildIdentifier(ctx, d.DllName);
            if (Present(d.ExtensionDot))
            {
                Match(ctx, d.ExtensionDot);
                int extAt = _pos;
                ctx.Extension = Child(IdentifierString(ctx, d.Extension), d.Extension!, extAt);
            }
            if (Present(d.AsKeyword))
            {
                Match(ctx, d.AsKeyword);
                ctx.Alias = ChildIdentifier(ctx, d.Alias);
            }
            var ps = d.Parameters;
            for (int i = 0; i < ps.Count; i++)
            {
                if (i > 0)
                {
                    Match(ctx, ps.GetSeparator(i - 1));
                }
                int pAt = _pos;
                var p = Child(Origin(Enter<XP.FoxdllparamContext>(ctx), ps[i]!, pAt), ps[i]!, pAt);
                p.Attributes = Attributes(p, ps[i]!.AttributeLists);
                p.Type = ChildDatatype(p, ps[i]!.Type);
                p.Address = MatchOpt(p, ps[i]!.AddressToken);
                if (Present(ps[i]!.Identifier))
                {
                    p.Name = ChildIdentifier(p, ps[i]!.Identifier);
                }
                Exit(p);
                ctx._foxdllparam = p;
                ctx._Params.Add(p);
            }
            Match(ctx, d.Eos);
            Exit(ctx);
        }

        // ---------------------------------------------------------------- XBase++

        /// <summary>
        /// XSharp.g4 <c>xppclass: Attributes=attributes? Modifiers=xppclassModifiers? C=CLASS (Namespace=nameDot)? Id=identifier TypeParameters?
        /// (From=(FROM|SHARING) BaseTypes+=datatype (COMMA BaseTypes+=datatype)*)? (IMPLEMENTS Implements+=datatype (COMMA ...)*)? (ConstraintsClauses+=...)*
        /// e=eos Members+=xppclassMember* ENDCLASS eos</c>.
        /// </summary>
        private void XppClass(ParserRuleContext parent, XppClassDeclarationSyntax c)
        {
            if (!Present(c.EndKeyword))
            {
                throw Gap("xppclass", "no ENDCLASS");
            }
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.XppclassContext>(parent), c, at), c, at);
            ctx.Attributes = Attributes(ctx, c.AttributeLists);
            if (c.Modifiers.Count > 0)
            {
                ctx.Modifiers = Child(Origin(TokenSet<XP.XppclassModifiersContext>(ctx, c.Modifiers), c, at), c, at, XsRole.Modifiers);
            }
            ctx.C = Match(ctx, c.Keyword);
            ctx.Namespace = TypeNamePrefix(ctx, c.NamePrefix, c.NamePrefixDot);
            ctx.Id = ChildIdentifier(ctx, c.Identifier);
            if (c.TypeParameterList != null)
            {
                ctx.TypeParameters = TypeParameters(ctx, c.TypeParameterList);
            }
            if (Present(c.FromKeyword))
            {
                ctx.From = Match(ctx, c.FromKeyword);
                for (int i = 0; i < c.BaseTypes.Count; i++)
                {
                    if (i > 0)
                    {
                        Match(ctx, c.BaseTypes.GetSeparator(i - 1));
                    }
                    var dt = ChildDatatype(ctx, c.BaseTypes[i]!);
                    ctx._datatype = dt;
                    ctx._BaseTypes.Add(dt);
                }
            }
            if (Present(c.ImplementsKeyword))
            {
                Match(ctx, c.ImplementsKeyword);
                for (int i = 0; i < c.Interfaces.Count; i++)
                {
                    if (i > 0)
                    {
                        Match(ctx, c.Interfaces.GetSeparator(i - 1));
                    }
                    var dt = ChildDatatype(ctx, c.Interfaces[i]!);
                    ctx._datatype = dt;
                    ctx._Implements.Add(dt);
                }
            }
            ConstraintClauses(ctx, c.ConstraintClauses, ctx._ConstraintsClauses, x => ctx._typeparameterconstraintsclause = x);
            ctx.e = ChildEos(ctx, c.Eos);
            foreach (var member in c.Members)
            {
                Unit(ctx, member, () => XppClassMember(ctx, member), m =>
                {
                    ctx._xppclassMember = m;
                    ctx._Members.Add(m);
                }, (p, e) => new NotBridgedXppMember(p, e.Kind, e.Reason));
            }
            Match(ctx, c.EndKeyword);
            Eos(ctx, c.EndEos);
            Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>xppclassMember</c>.</summary>
        private XP.XppclassMemberContext XppClassMember(ParserRuleContext parent, MemberDeclarationSyntax member)
        {
            switch (member)
            {
                case XppVisibilitySectionSyntax v:
                    {
                        // xppmethodvis: Vis=xppvisibility COLON eos
                        // the xppmethodvis is registered under the node (role Node) of the xppclsvisibility
                        int at = _pos;
                        var ctx = Origin(Enter<XP.XppclsvisibilityContext>(parent), v, at);
                        var m = Child(Origin(Enter<XP.XppmethodvisContext>(ctx), v, at), v, at);
                        m.Vis = XppVisibility(m, v.Visibility);
                        Match(m, v.ColonToken);
                        Eos(m, v.Eos);
                        ctx.Member = Exit(m);
                        return Exit(ctx);
                    }
                case XppClassVarsSyntax cv:
                    {
                        int at = _pos;
                        var ctx = Origin(Enter<XP.XppclsvarsContext>(parent), cv, at);
                        ctx.Member = XppClassVars(ctx, cv);
                        return Exit(ctx);
                    }
                case XppMethodDeclarationSyntax md:
                    {
                        int at = _pos;
                        var ctx = Origin(Enter<XP.XppclsdeclaremethodContext>(parent), md, at);
                        ctx.Member = XppDeclareMethod(ctx, md);
                        return Exit(ctx);
                    }
                case XppPropertyDeclarationSyntax pd:
                    {
                        // xppdeclareproperty: Attributes=attributes? Accessors=xppaccessors Modifiers=xppmemberModifiers? M=METHOD Id=identifier
                        //   (VAR VarName=identifier)? (AS Type=datatype)? end=eos
                        int at = _pos;
                        var ctx = Origin(Enter<XP.XppclspropertyContext>(parent), pd, at);
                        var m = Child(Origin(Enter<XP.XppdeclarepropertyContext>(ctx), pd, at), pd, at);
                        m.Attributes = Attributes(m, pd.AttributeLists);
                        m.Accessors = SideRole(Origin(TokenSet<XP.XppaccessorsContext>(m, pd.Accessors), pd, at), XsRole.Accessors);
                        if (pd.Modifiers.Count > 0)
                        {
                            m.Modifiers = Child(Origin(TokenSet<XP.XppmemberModifiersContext>(m, pd.Modifiers), pd, at), pd, at, XsRole.Modifiers);
                        }
                        m.M = Match(m, pd.Keyword);
                        m.Id = ChildIdentifier(m, pd.Identifier);
                        if (Present(pd.VarKeyword))
                        {
                            Match(m, pd.VarKeyword);
                            m.VarName = ChildIdentifier(m, pd.VarName);
                        }
                        if (Present(pd.AsKeyword))
                        {
                            Match(m, pd.AsKeyword);
                            m.Type = ChildDatatype(m, pd.Type!);
                        }
                        m.end = ChildEos(m, pd.Eos);
                        ctx.Member = Exit(m);
                        return Exit(ctx);
                    }
                case XppInlineMethodSyntax im:
                    {
                        // xppinlineMethod: Attributes=attributes? I=INLINE Accessors=xppaccessors? Modifiers=xppmemberModifiers? METHOD Sig=signature
                        //   end=eos StmtBlk=statementBlock (END METHOD eos)?
                        int at = _pos;
                        var ctx = Origin(Enter<XP.XppclsinlinemethodContext>(parent), im, at);
                        var m = Child(Origin(Enter<XP.XppinlineMethodContext>(ctx), im, at), im, at);
                        m.Attributes = Attributes(m, im.AttributeLists);
                        m.I = Match(m, im.InlineKeyword);
                        if (im.Accessors.Count > 0)
                        {
                            m.Accessors = SideRole(Origin(TokenSet<XP.XppaccessorsContext>(m, im.Accessors), im, at), XsRole.Accessors);
                        }
                        if (im.Modifiers.Count > 0)
                        {
                            m.Modifiers = Child(Origin(TokenSet<XP.XppmemberModifiersContext>(m, im.Modifiers), im, at), im, at, XsRole.Modifiers);
                        }
                        Match(m, im.Keyword);
                        m.Sig = Child(Origin(Signature(m, im.Identifier, im.TypeParameterList, im.ParameterList, im.AsKeyword, im.ReturnType, im.ConstraintClauses,
                            im.CallingConvention, im.ExpressionBody), im, at), im, at, XsRole.Signature);
                        m.end = ChildEos(m, im.Eos);
                        m.StmtBlk = ChildBlock(m, im.Body);
                        if (im.End != null)
                        {
                            Match(m, im.End.EndKeyword);
                            Match(m, im.End.TrailingToken);
                            Eos(m, im.End.Eos);
                        }
                        ctx.Member = Exit(m);
                        return Exit(ctx);
                    }
                default:
                    throw Gap(member, "XBase++ class member");
            }
        }

        private XP.XppvisibilityContext XppVisibility(ParserRuleContext parent, XsGreenToken? token)
        {
            var ctx = Enter<XP.XppvisibilityContext>(parent);
            ctx.Token = Match(ctx, token);
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>xppisin: (IS identifier)? (IN identifier)?</c> (both parts optional: an empty context is possible).</summary>
        private XP.XppisinContext XppIsIn(ParserRuleContext parent, XsGreenToken? isKeyword, XsGreenToken? isName, XsGreenToken? inKeyword, XsGreenToken? inName)
        {
            var ctx = Enter<XP.XppisinContext>(parent);
            if (Present(isKeyword))
            {
                Match(ctx, isKeyword);
                Identifier(ctx, isName);
            }
            if (Present(inKeyword))
            {
                Match(ctx, inKeyword);
                Identifier(ctx, inName);
            }
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>xppclassvars: Modifiers=xppmemberModifiers? VAR Vars+=identifier (Is=xppisin | ((COMMA Vars+=identifier)* (AS DataType=datatype)?))
        /// Shared=SHARED? ReadOnly=READONLY? Assignment=xppvarassignment? Nosave=NOSAVE? eos</c>. Both alternatives of the block can be empty;
        /// ANTLR then takes the first, so a single name without IS/IN, AS or a comma gets an empty <c>xppisin</c>.
        /// </summary>
        private XP.XppclassvarsContext XppClassVars(ParserRuleContext parent, XppClassVarsSyntax v)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.XppclassvarsContext>(parent), v, at), v, at);
            if (v.Modifiers.Count > 0)
            {
                ctx.Modifiers = Child(Origin(TokenSet<XP.XppmemberModifiersContext>(ctx, v.Modifiers), v, at), v, at, XsRole.Modifiers);
            }
            Match(ctx, v.VarKeyword);
            var ids = v.Identifiers;
            var first = ChildIdentifier(ctx, ids[0]!.Identifier);
            ctx._identifier = first;
            ctx._Vars.Add(first);
            bool isIn = Present(v.IsKeyword) || Present(v.InKeyword);
            if (isIn || (ids.Count == 1 && !Present(v.AsKeyword)))
            {
                ctx.Is = Child(XppIsIn(ctx, v.IsKeyword, v.IsName, v.InKeyword, v.InName), v, at, XsRole.IsIn);
            }
            else
            {
                for (int i = 1; i < ids.Count; i++)
                {
                    Match(ctx, ids.GetSeparator(i - 1));
                    var id = ChildIdentifier(ctx, ids[i]!.Identifier);
                    ctx._identifier = id;
                    ctx._Vars.Add(id);
                }
                if (Present(v.AsKeyword))
                {
                    Match(ctx, v.AsKeyword);
                    ctx.DataType = ChildDatatype(ctx, v.Type!);
                }
            }
            ctx.Shared = MatchOpt(ctx, v.SharedKeyword);
            ctx.ReadOnly = MatchOpt(ctx, v.ReadOnlyKeyword);
            if (Present(v.AssignmentKeyword))
            {
                var a = Enter<XP.XppvarassignmentContext>(ctx);
                Match(a, v.AssignmentKeyword);
                XppVisibility(a, v.AssignmentVisibility);
                ctx.Assignment = Exit(a);
            }
            ctx.Nosave = MatchOpt(ctx, v.NoSaveKeyword);
            ChildEos(ctx, v.Eos);
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>xppdeclareMethod: Attributes=attributes? Modifiers=xppmemberModifiers? METHOD Methods+=identifier xppdeclmethodparams?
        /// (Is=xppisin | (COMMA Methods+=identifier xppdeclmethodparams?)*) eos</c>; <c>xppdeclmethodparams: LPAREN (identifier (COMMA identifier)*)? RPAREN</c>.
        /// As in xppclassvars, a single name without IS/IN gets an empty <c>xppisin</c>.
        /// </summary>
        private XP.XppdeclareMethodContext XppDeclareMethod(ParserRuleContext parent, XppMethodDeclarationSyntax d)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.XppdeclareMethodContext>(parent), d, at), d, at);
            ctx.Attributes = Attributes(ctx, d.AttributeLists);
            if (d.Modifiers.Count > 0)
            {
                ctx.Modifiers = Child(Origin(TokenSet<XP.XppmemberModifiersContext>(ctx, d.Modifiers), d, at), d, at, XsRole.Modifiers);
            }
            Match(ctx, d.Keyword);
            var names = d.Names;
            XppDeclaredName(ctx, names[0]!);
            bool isIn = Present(d.IsKeyword) || Present(d.InKeyword);
            if (isIn || names.Count == 1)
            {
                ctx.Is = Child(XppIsIn(ctx, d.IsKeyword, d.IsName, d.InKeyword, d.InName), d, at, XsRole.IsIn);
            }
            else
            {
                for (int i = 1; i < names.Count; i++)
                {
                    Match(ctx, names.GetSeparator(i - 1));
                    XppDeclaredName(ctx, names[i]!);
                }
            }
            ChildEos(ctx, d.Eos);
            return Exit(ctx);
        }

        private void XppDeclaredName(XP.XppdeclareMethodContext ctx, XppDeclaredNameSyntax n)
        {
            var id = ChildIdentifier(ctx, n.Identifier);
            ctx._identifier = id;
            ctx._Methods.Add(id);
            if (Present(n.OpenParen))
            {
                var p = Enter<XP.XppdeclmethodparamsContext>(ctx);
                Match(p, n.OpenParen);
                var ps = n.Parameters;
                for (int i = 0; i < ps.Count; i++)
                {
                    if (i > 0)
                    {
                        Match(p, ps.GetSeparator(i - 1));
                    }
                    Identifier(p, ps[i]!.Identifier);
                }
                Match(p, n.CloseParen);
                Exit(p);
            }
        }

        /// <summary>
        /// XSharp.g4 <c>xppmethod: Attributes=attributes? Accessors=xppaccessors? Modifiers=xppmemberModifiers? M=METHOD (ClassId=identifier COLON)?
        /// Sig=signature end=eos StmtBlk=statementBlock (END METHOD eos)?</c>.
        /// </summary>
        private void XppMethod(ParserRuleContext parent, XppMethodSyntax m)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.XppmethodContext>(parent), m, at), m, at);
            ctx.Attributes = Attributes(ctx, m.AttributeLists);
            if (m.Accessors.Count > 0)
            {
                ctx.Accessors = SideRole(Origin(TokenSet<XP.XppaccessorsContext>(ctx, m.Accessors), m, at), XsRole.Accessors);
            }
            if (m.Modifiers.Count > 0)
            {
                ctx.Modifiers = Child(Origin(TokenSet<XP.XppmemberModifiersContext>(ctx, m.Modifiers), m, at), m, at, XsRole.Modifiers);
            }
            ctx.M = Match(ctx, m.Keyword);
            if (Present(m.ClassName))
            {
                ctx.ClassId = ChildIdentifier(ctx, m.ClassName);
                Match(ctx, m.ClassColon);
            }
            ctx.Sig = Child(Origin(Signature(ctx, m.Identifier, m.TypeParameterList, m.ParameterList, m.AsKeyword, m.ReturnType, m.ConstraintClauses, m.CallingConvention, m.ExpressionBody),
                m, at), m, at, XsRole.Signature);
            if (ctx.Sig.CallingConvention != null)
            {
                Origin(ctx.Sig.CallingConvention, m, at);
            }
            ctx.end = ChildEos(ctx, m.Eos);
            ctx.StmtBlk = ChildBlock(ctx, m.Body);
            if (m.End != null)
            {
                Match(ctx, m.End.EndKeyword);
                Match(ctx, m.End.TrailingToken);
                Eos(ctx, m.End.Eos);
            }
            Exit(ctx);
        }
    }
}
