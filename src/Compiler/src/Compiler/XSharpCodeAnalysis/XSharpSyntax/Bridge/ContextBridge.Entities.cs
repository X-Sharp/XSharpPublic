//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Linq;
using System.Reflection;
using Microsoft.CodeAnalysis;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Antlr4.Runtime;
using XP = LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;

namespace XSharp.Syntax.Bridge
{
    using XSharp.Syntax.InternalSyntax;
    using CoreSyntax = Microsoft.CodeAnalysis.Syntax.InternalSyntax;

    /// <summary>The bridge for the source rule, the entities and the class members (XSharp.g4 source, entity, funcproc, class_, classmember, ...).</summary>
    internal sealed partial class ContextBridge
    {
        /// <summary>XSharp.g4 <c>source: (Entities+=entity)* EOF</c>.</summary>
        public XSharpParserRuleContext BuildSource(CompilationUnitSyntax unit)
        {
            _pos = 0;
            NotBridged.Clear();
            if (unit.Members.Count == 1 && unit.Members[0] is MacroScriptSyntax macro)
            {
                return MacroScript(macro);
            }
            if (_options.Dialect == LanguageService.CodeAnalysis.XSharp.XSharpDialect.FoxPro)
            {
                return FoxSource(unit);
            }
            var src = Enter<XP.SourceContext>(null);
            foreach (var member in unit.Members)
            {
                Unit(src, member, () => Entity(src, member), entity =>
                {
                    src._entity = entity;
                    src._Entities.Add(entity);
                }, member: false);
            }
            if (_pos != _tokens.Count)
            {
                throw new NotBridgedException("source", "tokens left after the last entity at ordinal " + _pos);
            }
            src.AddChild(_eof);
            src.stop = _eof;    // matchedEOF: ExitRule takes LT(1)
            return src;
        }

        /// <summary>
        /// XSharp.g4 <c>macroScript: ( CbExpr=codeblock | Code=codeblockCode ) EOS EOF</c>, the root of a macro of the full macro compiler.
        /// The macro node is the origin; the codeblock is registered with the role Value, the codeblock body with the role Code.
        /// </summary>
        private XSharpParserRuleContext MacroScript(MacroScriptSyntax macro)
        {
            int at = _pos;
            var ctx = Origin(Enter<XP.MacroScriptContext>(null), macro, at);
            if (macro.Codeblock != null)
            {
                ctx.CbExpr = Child(Codeblock(ctx, macro.Codeblock, at), macro, at, XsRole.Value);
            }
            else
            {
                ctx.Code = CodeblockCode(ctx, macro, at, macro.Expressions, null, null);
            }
            if (Present(macro.Eos))
            {
                Match(ctx, macro.Eos);
            }
            if (_pos != _tokens.Count)
            {
                throw new NotBridgedException("macroScript", "tokens left after the macro at ordinal " + _pos);
            }
            ctx.AddChild(_eof);
            ctx.stop = _eof;    // matchedEOF: ExitRule takes LT(1)
            return ctx;
        }

        /// <summary>XSharp.g4 <c>entity</c>, registered by its declaration: a namespace lowered from the new tree reads it from there.</summary>
        private XP.EntityContext Entity(ParserRuleContext parent, MemberDeclarationSyntax member)
        {
            int at = _pos;
            var entity = Child(Enter<XP.EntityContext>(parent), member, at, XsRole.Member);
            switch (member)
            {
                case UsingDirectiveSyntax u:
                    Using(entity, u);
                    break;
                case FunctionDeclarationSyntax f:
                    Funcproc(entity, f);
                    break;
                case TypeDeclarationSyntax t:
                    TypeDecl(entity, t);
                    break;
                case NamespaceDeclarationSyntax n:
                    Namespace(entity, n);
                    break;
                case DefineDeclarationSyntax d:
                    Vodefine(entity, d);
                    break;
                case GlobalDeclarationSyntax g:
                    Voglobal(entity, g);
                    break;
                case MethodDeclarationSyntax m:
                    Method(entity, m);
                    break;
                case ConstructorDeclarationSyntax c:
                    Constructor(entity, c);
                    break;
                case DestructorDeclarationSyntax d:
                    Destructor(entity, d);
                    break;
                case VoStructDeclarationSyntax v:
                    Vostruct(entity, v);
                    break;
                case DllDeclarationSyntax dll:
                    Vodll(entity, dll);
                    break;
                case GlobalAttributeDeclarationSyntax ga:
                    GlobalAttributes(entity, ga);
                    break;
                case DelegateDeclarationSyntax dd:
                    Delegate(entity, dd);
                    break;
                case EnumDeclarationSyntax en:
                    Enum(entity, en);
                    break;
                case EventDeclarationSyntax ev:
                    Event(entity, ev);
                    break;
                case FileWideVariableDeclarationSyntax fw:
                    FileWideVar(entity, fw);
                    break;
                case FoxClassDeclarationSyntax fc when IsFox:
                    FoxClass(entity, fc);
                    break;
                case FoxDllDeclarationSyntax fd when IsFox:
                    FoxDll(entity, fd);
                    break;
                case FoxFileWideVariableDeclarationSyntax ffw when IsFox:
                    FoxFileWideVar(entity, ffw);
                    break;
                case XppClassDeclarationSyntax xc when IsXpp:
                    XppClass(entity, xc);
                    break;
                case XppMethodSyntax xm when IsXpp:
                    XppMethod(entity, xm);
                    break;
                default:
                    throw Gap(member, "entity");
            }
            PlainWrapper(entity);
            return Exit(entity);
        }

        // ---------------------------------------------------------------- token lists (modifiers)

        private static readonly ConcurrentDictionary<Type, (FieldInfo List, FieldInfo? Last)> s_tokenSetFields = new ConcurrentDictionary<Type, (FieldInfo, FieldInfo?)>();

        /// <summary>
        /// <c>( Tokens+=(A | B | ...) )+</c>: the generated parser adds each token to <c>_Tokens</c> and keeps the last one in its
        /// <c>_tsetNNN</c> field (the per-token fields stay null).
        /// </summary>
        private T TokenSet<T>(ParserRuleContext parent, CoreSyntax.SyntaxList<XsGreenToken> tokens) where T : ParserRuleContext
        {
            var ctx = Enter<T>(parent);
            var (listField, lastField) = s_tokenSetFields.GetOrAdd(typeof(T), t => (
                t.GetField("_Tokens")!,
                t.GetFields().FirstOrDefault(f => f.Name.StartsWith("_tset", StringComparison.Ordinal))));
            var list = (IList<IToken>)listField.GetValue(ctx)!;
            foreach (var token in tokens)
            {
                var t = Match(ctx, token);
                list.Add(t);
                lastField?.SetValue(ctx, t);
            }
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>parameterDeclMods: Tokens+=(AS | REF | OUT | IS | PARAMS | IN) CONST?</c>.</summary>
        private XP.ParameterDeclModsContext ParameterDeclMods(ParserRuleContext parent, XsGreenToken? mod, XsGreenToken? constKeyword)
        {
            var ctx = Enter<XP.ParameterDeclModsContext>(parent);
            var t = Match(ctx, mod);
            ctx._tset979 = t;
            ctx._Tokens.Add(t);
            MatchOpt(ctx, constKeyword);
            return Exit(ctx);
        }

        // ---------------------------------------------------------------- attributes

        /// <summary>XSharp.g4 <c>attributes: (AttrBlk+=attributeBlock)+</c>.</summary>
        private XP.AttributesContext? Attributes(ParserRuleContext parent, CoreSyntax.SyntaxList<AttributeListSyntax> lists)
        {
            if (lists.Count == 0)
            {
                return null;
            }
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.AttributesContext>(parent), lists.Node!, at), lists[0]!, at, XsRole.Attributes);
            foreach (var list in lists)
            {
                int blkAt = _pos;
                var blk = Child(Enter<XP.AttributeBlockContext>(ctx), list, blkAt);
                if (TypeOf(list.OpenBracketToken) == XSharpLexer.BRACKETED_STRING_CONST)
                {
                    // attributeBlock: String=BRACKETED_STRING_CONST (VO: the lexer makes [...] one token). The transformation
                    // parses the string with ANTLR's parser, so the block has no origin.
                    blk.String = Match(blk, list.OpenBracketToken);
                    Exit(blk);
                    ctx._attributeBlock = blk;
                    ctx._AttrBlk.Add(blk);
                    continue;
                }
                Origin(blk, list, blkAt);
                Match(blk, list.OpenBracketToken);
                if (list.Target != null)
                {
                    int targetAt = _pos;
                    var target = Child(Origin(Enter<XP.AttributeTargetContext>(blk), list.Target, targetAt), list.Target, targetAt);
                    target.Token = Match(target, list.Target.Identifier);
                    Match(target, list.Target.ColonToken);
                    blk.Target = Exit(target);
                }
                var attrs = list.Attributes;
                for (int i = 0; i < attrs.Count; i++)
                {
                    if (i > 0)
                    {
                        Match(blk, attrs.GetSeparator(i - 1));
                    }
                    var a = Attribute(blk, attrs[i]!);
                    blk._attribute = a;
                    blk._Attributes.Add(a);
                }
                Match(blk, list.CloseBracketToken);
                Exit(blk);
                ctx._attributeBlock = blk;
                ctx._AttrBlk.Add(blk);
            }
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>attribute: Name=name (LPAREN (Params+=attributeParam (COMMA Params+=attributeParam)*)? RPAREN)?</c>.</summary>
        private XP.AttributeContext Attribute(ParserRuleContext parent, AttributeSyntax attr)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.AttributeContext>(parent), attr, at), attr, at);
            ctx.Name = Child(Name(ctx, attr.Name), attr.Name, at);
            if (attr.ArgumentList != null)
            {
                var al = attr.ArgumentList;
                Match(ctx, al.OpenParenToken);
                var args = al.Arguments;
                for (int i = 0; i < args.Count; i++)
                {
                    if (i > 0)
                    {
                        Match(ctx, args.GetSeparator(i - 1));
                    }
                    var a = args[i];
                    XP.AttributeParamContext p;
                    int argAt = _pos;
                    if (a!.Name != null)
                    {
                        var pp = Child(Origin(Enter<XP.PropertyAttributeParamContext>(ctx), a, argAt), a, argAt);
                        pp.Name = Child(IdentifierName(pp, a.Name), a.Name, argAt);
                        pp.Op = AssignOperator(pp, a.AssignToken);
                        pp.Expr = ChildExpr(pp, a.Expression);
                        p = Exit(pp);
                    }
                    else
                    {
                        var ep = Child(Origin(Enter<XP.ExprAttributeParamContext>(ctx), a, argAt), a, argAt);
                        ep.Expr = ChildExpr(ep, a.Expression);
                        p = Exit(ep);
                    }
                    ctx._attributeParam = p;
                    ctx._Params.Add(p);
                }
                Match(ctx, al.CloseParenToken);
            }
            return Exit(ctx);
        }

        // ---------------------------------------------------------------- signatures and parameters

        /// <summary>XSharp.g4 <c>parameterList: LPAREN (Params+=parameter (COMMA Params+=parameter)*)? RPAREN</c>.</summary>
        private XP.ParameterListContext ParameterList(ParserRuleContext parent, ParameterListSyntax list)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.ParameterListContext>(parent), list, at), list, at);
            Match(ctx, list.OpenParenToken);
            var ps = list.Parameters;
            for (int i = 0; i < ps.Count; i++)
            {
                if (i > 0)
                {
                    Match(ctx, ps.GetSeparator(i - 1));
                }
                var p = Parameter(ctx, ps[i]!);
                ctx._parameter = p;
                ctx._Params.Add(p);
            }
            Match(ctx, list.CloseParenToken);
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>parameter: (Attributes=attributes)? Self=SELF? Id=identifier (Op=assignoperator Default=expression)?
        /// (Modifiers=parameterDeclMods Type=datatype)? | Ellipsis=ELLIPSIS</c>.
        /// </summary>
        private XP.ParameterContext Parameter(ParserRuleContext parent, ParameterSyntax p)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.ParameterContext>(parent), p, at), p, at);
            if (TypeOf(p.Identifier) == XSharpLexer.ELLIPSIS)
            {
                ctx.Ellipsis = Match(ctx, p.Identifier);
                return Exit(ctx);
            }
            ctx.Attributes = Attributes(ctx, p.AttributeLists);
            ctx.Self = MatchOpt(ctx, p.SelfKeyword);
            int idAt = _pos;
            ctx.Id = Child(Identifier(ctx, p.Identifier), p.Identifier, idAt);
            if (Present(p.AssignToken))
            {
                ctx.Op = AssignOperator(ctx, p.AssignToken);
                ctx.Default = ChildExpr(ctx, p.DefaultValue!);
            }
            if (Present(p.AsKeyword))
            {
                // the modifiers have no node: keyed by their token, lowered from the parameter
                int modsAt = _pos;
                ctx.Modifiers = Child(Origin(ParameterDeclMods(ctx, p.AsKeyword, p.ConstKeyword), p, at), p.AsKeyword!, modsAt);
                int typeAt = _pos;
                ctx.Type = Child(Datatype(ctx, p.Type!), p.Type!, typeAt);
            }
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>signature: Id=identifier TypeParameters=typeparameters? (ParamList=parameterList)? (AS Type=datatype)?
        /// (ConstraintsClauses+=typeparameterconstraintsclause)* (CallingConvention=callingconvention)? (UDCSEP ExpressionBody=expression)?</c>.
        /// </summary>
        private XP.SignatureContext Signature(ParserRuleContext parent, XsGreenToken? id, TypeParameterListSyntax? typeParameters, ParameterListSyntax? parameters,
            XsGreenToken? asKeyword, TypeSyntax? returnType, CoreSyntax.SyntaxList<TypeParameterConstraintClauseSyntax> constraints, XsGreenToken? callingConvention,
            ArrowExpressionClauseSyntax? expressionBody)
        {
            // the parts are registered by their nodes and tokens: a declaration lowered from the new tree reads them from there
            var ctx = Enter<XP.SignatureContext>(parent);
            int idAt = _pos;
            ctx.Id = Identifier(ctx, id);
            if (id != null)
            {
                Child(ctx.Id, id, idAt);
            }
            if (typeParameters != null)
            {
                ctx.TypeParameters = TypeParameters(ctx, typeParameters);
            }
            if (parameters != null)
            {
                ctx.ParamList = ParameterList(ctx, parameters);
            }
            if (Present(asKeyword))
            {
                Match(ctx, asKeyword);
                int typeAt = _pos;
                ctx.Type = Child(Datatype(ctx, returnType!), returnType!, typeAt);
            }
            ConstraintClauses(ctx, constraints, ctx._ConstraintsClauses, c => ctx._typeparameterconstraintsclause = c);
            if (Present(callingConvention))
            {
                int ccAt = _pos;
                var cc = Enter<XP.CallingconventionContext>(ctx);
                cc.Convention = Match(cc, callingConvention);
                ctx.CallingConvention = Child(Exit(cc), callingConvention!, ccAt);
            }
            if (expressionBody != null)
            {
                Match(ctx, expressionBody.ArrowToken);
                ctx.ExpressionBody = ChildExpr(ctx, expressionBody.Expression);
            }
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>vodummyclauses: (EXPORT LOCAL)? (DLLEXPORT STRING_CONST)?</c>.</summary>
        private void Vodummyclauses(ParserRuleContext parent, XsGreenToken? export, XsGreenToken? local, XsGreenToken? dllExport, XsGreenToken? dllExportName)
        {
            var ctx = Enter<XP.VodummyclausesContext>(parent);
            MatchOpt(ctx, export);
            MatchOpt(ctx, local);
            MatchOpt(ctx, dllExport);
            MatchOpt(ctx, dllExportName);
            Exit(ctx);
        }

        // ---------------------------------------------------------------- global entities

        /// <summary>XSharp.g4 <c>using_: (Global=GLOBAL)? USING (Static=STATIC)? (Unsafe=UNSAFE)? (Alias=identifierName Op=assignoperator)? Name=name EOS</c>.</summary>
        private void Using(ParserRuleContext parent, UsingDirectiveSyntax u)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.Using_Context>(parent), u, at), u, at);
            ctx.Global = MatchOpt(ctx, u.GlobalKeyword);
            Match(ctx, u.UsingKeyword);
            ctx.Static = MatchOpt(ctx, u.StaticKeyword);
            ctx.Unsafe = MatchOpt(ctx, u.UnsafeKeyword);
            if (u.Alias != null)
            {
                int aliasAt = _pos;
                ctx.Alias = Child(IdentifierName(ctx, u.Alias), u.Alias, aliasAt);
                ctx.Op = AssignOperator(ctx, u.AliasAssignToken);
            }
            int nameAt = _pos;
            ctx.Name = Child(Name(ctx, u.Name), u.Name, nameAt);
            Match(ctx, u.Eos);
            Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>funcproc: (Attributes=attributes)? (Modifiers=funcprocModifiers)? InitExit=(INIT|EXIT)? T=funcproctype Sig=signature
        /// InitExit=(INIT1|INIT2|INIT3|EXIT)? vodummyclauses end=eos StmtBlk=statementBlock ((T1=(ENDFUNC|ENDPROC) | (END T2=funcproctype)) EOS)?</c>.
        /// </summary>
        private void Funcproc(ParserRuleContext parent, FunctionDeclarationSyntax f)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.FuncprocContext>(parent), f, at), f, at);
            ctx.Attributes = Attributes(ctx, f.AttributeLists);
            if (f.Modifiers.Count > 0)
            {
                ctx.Modifiers = Child(Origin(TokenSet<XP.FuncprocModifiersContext>(ctx, f.Modifiers), f, at), f, at, XsRole.Modifiers);
            }
            if (Present(f.InitExitPrefix))
            {
                ctx.InitExit = Match(ctx, f.InitExitPrefix);
            }
            var ft = Enter<XP.FuncproctypeContext>(ctx);
            ft.Token = Match(ft, f.Keyword);
            ctx.T = Exit(ft);
            ctx.Sig = Child(Origin(Signature(ctx, f.Identifier, f.TypeParameterList, f.ParameterList, f.AsKeyword, f.ReturnType, f.ConstraintClauses, f.CallingConvention, f.ExpressionBody),
                f, at), f, at, XsRole.Signature);
            if (ctx.Sig.CallingConvention != null)
            {
                Origin(ctx.Sig.CallingConvention, f, at);
            }
            if (Present(f.InitExitClause))
            {
                ctx.InitExit = Match(ctx, f.InitExitClause);
            }
            Vodummyclauses(ctx, f.ExportKeyword, f.LocalKeyword, f.DllExportKeyword, f.DllExportName);
            ctx.end = ChildEos(ctx, f.Eos);
            ctx.StmtBlk = ChildBlock(ctx, f.Body);
            if (f.End != null)
            {
                if (Present(f.End.TrailingToken))
                {
                    Match(ctx, f.End.EndKeyword);
                    var t2 = Enter<XP.FuncproctypeContext>(ctx);
                    t2.Token = Match(t2, f.End.TrailingToken);
                    ctx.T2 = Exit(t2);
                }
                else
                {
                    ctx.T1 = Match(ctx, f.End.EndKeyword);
                }
                Match(ctx, f.End.Eos);
            }
            Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>vodefine: (Modifiers=funcprocModifiers)? D=DEFINE Id=identifier Op=assignoperator Expr=expression (AS DataType=datatype)? end=EOS</c>.</summary>
        private void Vodefine(ParserRuleContext parent, DefineDeclarationSyntax d)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.VodefineContext>(parent), d, at), d, at);
            if (d.Modifiers.Count > 0)
            {
                ctx.Modifiers = Child(Origin(TokenSet<XP.FuncprocModifiersContext>(ctx, d.Modifiers), d, at), d, at, XsRole.Modifiers);
            }
            ctx.D = Match(ctx, d.DefineKeyword);
            ctx.Id = ChildIdentifier(ctx, d.Identifier);
            ctx.Op = AssignOperator(ctx, d.AssignToken);
            ctx.Expr = ChildExpr(ctx, d.Value);
            if (Present(d.AsKeyword))
            {
                Match(ctx, d.AsKeyword);
                ctx.DataType = ChildDatatype(ctx, d.Type!);
            }
            ctx.end = Match(ctx, d.Eos);
            Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>voglobal: (Attributes)? (Modifiers=funcprocModifiers)? Global=GLOBAL (Const=CONST)? Vars+=classvar (COMMA Vars+=classvar)* end=EOS
        /// | (Attributes)? Static=STATIC (Const=CONST)? Vars+=classvar (COMMA Vars+=classvar)* end=EOS</c>.
        /// </summary>
        private void Voglobal(ParserRuleContext parent, GlobalDeclarationSyntax g)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.VoglobalContext>(parent), g, at), g, at);
            ctx.Attributes = Attributes(ctx, g.AttributeLists);
            if (Present(g.GlobalKeyword))
            {
                if (g.Modifiers.Count > 0)
                {
                    ctx.Modifiers = Child(Origin(TokenSet<XP.FuncprocModifiersContext>(ctx, g.Modifiers), g, at), g, at, XsRole.Modifiers);
                }
                ctx.Global = Match(ctx, g.GlobalKeyword);
            }
            else
            {
                if (g.Modifiers.Count != 1 || TypeOf(g.Modifiers[0]) != XSharpLexer.STATIC)
                {
                    throw Gap("voglobal", "modifiers without GLOBAL");
                }
                ctx.Static = Match(ctx, g.Modifiers[0]);
            }
            ctx.Const = MatchOpt(ctx, g.ConstKeyword);
            var decls = g.Declarators;
            for (int i = 0; i < decls.Count; i++)
            {
                if (i > 0)
                {
                    Match(ctx, decls.GetSeparator(i - 1));
                }
                // lowered from its context like the classvar of a field declaration, registered by its declarator
                int cvAt = _pos;
                var cv = Child(Classvar(ctx, decls[i]!), decls[i]!, cvAt);
                ctx._classvar = cv;
                ctx._Vars.Add(cv);
            }
            ctx.end = Match(ctx, g.Eos);
            Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>classvar: (Dim=DIM)? Id=identifier (LBRKT ArraySub=arraysub RBRKT)? (Op=assignoperator Initializer=expression)?
        /// (As=(AS | IS) DataType=datatype)?</c>.
        /// </summary>
        private XP.ClassvarContext Classvar(ParserRuleContext parent, VariableDeclaratorSyntax d)
        {
            var ctx = Enter<XP.ClassvarContext>(parent);
            foreach (var mod in d.Modifiers)
            {
                if (TypeOf(mod) != XSharpLexer.DIM)
                {
                    throw Gap("classvar", "modifier " + mod?.Text);
                }
                ctx.Dim = Match(ctx, mod);
            }
            if (Present(d.MKeyword))
            {
                throw Gap("classvar", "M. prefix");
            }
            ctx.Id = Identifier(ctx, d.Identifier);
            if (Present(d.OpenBracketToken))
            {
                Match(ctx, d.OpenBracketToken);
                ctx.ArraySub = Arraysub(ctx, d.Dimensions);
                Match(ctx, d.CloseBracketToken);
            }
            if (Present(d.AssignToken))
            {
                ctx.Op = AssignOperator(ctx, d.AssignToken);
                ctx.Initializer = Expr(ctx, d.Initializer!);
            }
            if (Present(d.AsKeyword))
            {
                ctx.As = Match(ctx, d.AsKeyword);
                ctx.DataType = Datatype(ctx, d.Type!);
            }
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>namespace_: BEGIN NAMESPACE Name=name e=eos (Entities+=entity)* (END NAMESPACE End=EOS)?
        /// | NAMESPACE Name=name e=eos (Entities+=entity)*</c>.
        /// </summary>
        private void Namespace(ParserRuleContext parent, NamespaceDeclarationSyntax n)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.Namespace_Context>(parent), n, at), n, at);
            MatchOpt(ctx, n.BeginKeyword);
            Match(ctx, n.NamespaceKeyword);
            int nameAt = _pos;
            ctx.Name = Child(Name(ctx, n.Name), n.Name, nameAt);
            ctx.e = ChildEos(ctx, n.Eos);
            foreach (var member in n.Members)
            {
                Unit(ctx, member, () => Entity(ctx, member), entity =>
                {
                    ctx._entity = entity;
                    ctx._Entities.Add(entity);
                }, member: false);
            }
            if (n.End != null)
            {
                Match(ctx, n.End.EndKeyword);
                Match(ctx, n.End.TrailingToken);
                ctx.End = Match(ctx, n.End.Eos);
            }
            Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>vodll: (Attributes)? (Modifiers=funcprocModifiers)? D=DLL T=funcproctype Id=identifier (ParamList=parameterList)?
        /// (AS Type=datatype)? (CallingConvention=dllcallconv)? COLON Dll=identifierString (DOT Extension=identifierString)?
        /// (Ordinal=REAL_CONST | DOT Entrypoint=identifierString Address=ADDROF? Number=INT_CONST? (NEQ2 INT_CONST)?) (CharSet=(AUTO | ID))? EOS</c>.
        /// </summary>
        private void Vodll(ParserRuleContext parent, DllDeclarationSyntax d)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.VodllContext>(parent), d, at), d, at);
            ctx.Attributes = Attributes(ctx, d.AttributeLists);
            if (d.Modifiers.Count > 0)
            {
                ctx.Modifiers = Child(Origin(TokenSet<XP.FuncprocModifiersContext>(ctx, d.Modifiers), d, at), d, at, XsRole.Modifiers);
            }
            ctx.D = Match(ctx, d.DllKeyword);
            var ft = Enter<XP.FuncproctypeContext>(ctx);
            ft.Token = Match(ft, d.Keyword);
            ctx.T = Exit(ft);
            ctx.Id = ChildIdentifier(ctx, d.Identifier);
            if (d.ParameterList != null)
            {
                ctx.ParamList = ParameterList(ctx, d.ParameterList);
            }
            if (Present(d.AsKeyword))
            {
                Match(ctx, d.AsKeyword);
                ctx.Type = ChildDatatype(ctx, d.ReturnType!);
            }
            if (Present(d.CallingConvention))
            {
                // registered by its token: the calling convention has no node of its own
                int ccAt = _pos;
                var cc = Enter<XP.DllcallconvContext>(ctx);
                cc.Cc = Match(cc, d.CallingConvention);
                ctx.CallingConvention = Child(Exit(cc), d.CallingConvention!, ccAt);
            }
            Match(ctx, d.ColonToken);
            var t = d.Target ?? throw Gap("vodll", "no target");
            ctx.Dll = IdentifierString(ctx, t.DllName);
            if (Present(t.ExtensionDot))
            {
                Match(ctx, t.ExtensionDot);
                ctx.Extension = IdentifierString(ctx, t.Extension);
            }
            if (Present(t.Ordinal))
            {
                ctx.Ordinal = Match(ctx, t.Ordinal);
            }
            else
            {
                Match(ctx, t.EntryDot);
                ctx.Entrypoint = IdentifierString(ctx, t.EntryPoint);
                ctx.Address = MatchOpt(ctx, t.AddressToken);
                ctx.Number = MatchOpt(ctx, t.Number);
                MatchOpt(ctx, t.HintToken);
                MatchOpt(ctx, t.HintNumber);
            }
            ctx.CharSet = MatchOpt(ctx, t.CharSet);
            Match(ctx, d.Eos);
            Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>identifierString: ID | STRING_CONST | keywordsoft | xbaseType | nativeType</c>.</summary>
        private XP.IdentifierStringContext IdentifierString(ParserRuleContext parent, XsGreenToken? token)
        {
            var ctx = Enter<XP.IdentifierStringContext>(parent);
            int type = TypeOf(token);
            if (type == XSharpLexer.ID || type == XSharpLexer.STRING_CONST)
            {
                Match(ctx, token);
            }
            else if (s_keywordSoft.Contains(type))
            {
                var kw = Enter<XP.KeywordsoftContext>(ctx);
                kw.Token = Match(kw, token);
                Exit(kw);
            }
            else if (s_xbaseType.Contains(type))
            {
                XbaseType(ctx, token);
            }
            else if (s_nativeType.Contains(type))
            {
                NativeType(ctx, token);
            }
            else
            {
                throw Gap("identifierString", "token " + type);
            }
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>vostruct: (Modifiers=votypeModifiers)? V=VOSTRUCT (Namespace=nameDot)? Id=identifier (ALIGN Alignment=INT_CONST)? e=eos
        /// (Members+=vostructmember)+ (END VOSTRUCT End=EOS)?</c>; <c>vounion</c> likewise.
        /// </summary>
        private void Vostruct(ParserRuleContext parent, VoStructDeclarationSyntax v)
        {
            int at = _pos;
            ParserRuleContext ctx;
            if (v.Kind == XsSyntaxKind.VoUnionDeclaration)
            {
                var u = Child(Origin(Enter<XP.VounionContext>(parent), v, at), v, at);
                if (v.Modifiers.Count > 0)
                {
                    u.Modifiers = Child(Origin(TokenSet<XP.VotypeModifiersContext>(u, v.Modifiers), v, at), v, at, XsRole.Modifiers);
                }
                u.U = Match(u, v.Keyword);
                u.Namespace = TypeNamePrefix(u, v.NamespacePrefix, v.NamespaceDot);
                u.Id = ChildIdentifier(u, v.Identifier);
                u.e = ChildEos(u, v.Eos);
                foreach (var m in v.Members)
                {
                    var mc = VostructMember(u, m);
                    u._vostructmember = mc;
                    u._Members.Add(mc);
                }
                if (v.End != null)
                {
                    Match(u, v.End.EndKeyword);
                    Match(u, v.End.TrailingToken);
                    u.End = Match(u, v.End.Eos);
                }
                ctx = u;
            }
            else
            {
                var s = Child(Origin(Enter<XP.VostructContext>(parent), v, at), v, at);
                if (v.Modifiers.Count > 0)
                {
                    s.Modifiers = Child(Origin(TokenSet<XP.VotypeModifiersContext>(s, v.Modifiers), v, at), v, at, XsRole.Modifiers);
                }
                s.V = Match(s, v.Keyword);
                s.Namespace = TypeNamePrefix(s, v.NamespacePrefix, v.NamespaceDot);
                s.Id = ChildIdentifier(s, v.Identifier);
                if (Present(v.AlignKeyword))
                {
                    Match(s, v.AlignKeyword);
                    s.Alignment = Match(s, v.Alignment);
                }
                s.e = ChildEos(s, v.Eos);
                foreach (var m in v.Members)
                {
                    var mc = VostructMember(s, m);
                    s._vostructmember = mc;
                    s._Members.Add(mc);
                }
                if (v.End != null)
                {
                    Match(s, v.End.EndKeyword);
                    Match(s, v.End.TrailingToken);
                    s.End = Match(s, v.End.Eos);
                }
                ctx = s;
            }
            Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>vostructmember: MEMBER Dim=DIM Id=identifier LBRKT ArraySub=arraysub RBRKT (As=(AS | IS) DataType=datatype)? eos
        /// | MEMBER Id=identifier (As=(AS | IS) DataType=datatype)? eos</c>.
        /// </summary>
        private XP.VostructmemberContext VostructMember(ParserRuleContext parent, VoStructMemberDeclarationSyntax m)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.VostructmemberContext>(parent), m, at), m, at);
            Match(ctx, m.MemberKeyword);
            ctx.Dim = MatchOpt(ctx, m.DimKeyword);
            ctx.Id = ChildIdentifier(ctx, m.Identifier);
            if (Present(m.OpenBracketToken))
            {
                // the dimensions have no node of their own: registered by the bracket before them
                int subAt = _pos;
                Match(ctx, m.OpenBracketToken);
                ctx.ArraySub = Child(Arraysub(ctx, m.Dimensions), m.OpenBracketToken!, subAt);
                Match(ctx, m.CloseBracketToken);
            }
            if (Present(m.AsKeyword))
            {
                ctx.As = Match(ctx, m.AsKeyword);
                ctx.DataType = ChildDatatype(ctx, m.Type!);
            }
            Eos(ctx, m.Eos);
            return Exit(ctx);
        }

        // ---------------------------------------------------------------- types

        /// <summary>XSharp.g4 <c>class_</c>, <c>structure_</c>, <c>interface_</c>.</summary>
        private ParserRuleContext TypeDecl(ParserRuleContext parent, TypeDeclarationSyntax t)
        {
            if (t.End == null)
            {
                throw Gap("type", "no END");
            }
            int at = _pos;
            switch (t.Kind)
            {
                case XsSyntaxKind.ClassDeclaration:
                case XsSyntaxKind.RecordDeclaration:
                    {
                        var ctx = Child(Origin(Enter<XP.Class_Context>(parent), t, at), t, at);
                        ctx.Attributes = Attributes(ctx, t.AttributeLists);
                        ctx.Modifiers = TypeModifiers(ctx, t, t.Modifiers, at);
                        if (Present(t.RecordKeyword))
                        {
                            ctx.R = Match(ctx, t.RecordKeyword);
                        }
                        if (Present(t.Keyword))
                        {
                            ctx.C = Match(ctx, t.Keyword);
                        }
                        ctx.Namespace = TypeNamePrefix(ctx, t.NamePrefix, t.NamePrefixDot);
                        ctx.Id = ChildIdentifier(ctx, t.Identifier);
                        if (t.TypeParameterList != null)
                        {
                            ctx.TypeParameters = TypeParameters(ctx, t.TypeParameterList);
                        }
                        if (t.ParameterList != null)
                        {
                            ctx.ParamList = ParameterList(ctx, t.ParameterList);
                        }
                        if (Present(t.InheritKeyword))
                        {
                            Match(ctx, t.InheritKeyword);
                            if (t.BaseTypes.Count != 1)
                            {
                                throw Gap("class_", "base type count");
                            }
                            ctx.BaseType = ChildDatatype(ctx, t.BaseTypes[0]!);
                        }
                        if (Present(t.ImplementsKeyword))
                        {
                            Match(ctx, t.ImplementsKeyword);
                            TypeList(ctx, t.Interfaces, ctx._Implements, dt => ctx._datatype = dt);
                        }
                        ConstraintClauses(ctx, t.ConstraintClauses, ctx._ConstraintsClauses, c => ctx._typeparameterconstraintsclause = c);
                        ctx.e = ChildEos(ctx, t.Eos);
                        Members(ctx, t.Members, ctx._Members, m => ctx._classmember = m);
                        Match(ctx, t.End!.EndKeyword);
                        var trailing = t.End.TrailingToken;
                        if (TypeOf(trailing) == XSharpLexer.RECORD)
                        {
                            ctx.R2 = Match(ctx, trailing);
                        }
                        else
                        {
                            ctx.C2 = Match(ctx, trailing);
                        }
                        ctx.End = Match(ctx, t.End.Eos);
                        return Exit(ctx);
                    }
                case XsSyntaxKind.StructureDeclaration:
                    {
                        var ctx = Child(Origin(Enter<XP.Structure_Context>(parent), t, at), t, at);
                        ctx.Attributes = Attributes(ctx, t.AttributeLists);
                        ctx.Modifiers = TypeModifiers(ctx, t, t.Modifiers, at);
                        ctx.R = MatchOpt(ctx, t.RecordKeyword);
                        ctx.S = Match(ctx, t.Keyword);
                        ctx.Namespace = TypeNamePrefix(ctx, t.NamePrefix, t.NamePrefixDot);
                        ctx.Id = ChildIdentifier(ctx, t.Identifier);
                        if (t.TypeParameterList != null)
                        {
                            ctx.TypeParameters = TypeParameters(ctx, t.TypeParameterList);
                        }
                        if (t.ParameterList != null)
                        {
                            ctx.ParamList = ParameterList(ctx, t.ParameterList);
                        }
                        if (Present(t.InheritKeyword))
                        {
                            throw Gap("structure_", "INHERIT");
                        }
                        if (Present(t.ImplementsKeyword))
                        {
                            Match(ctx, t.ImplementsKeyword);
                            TypeList(ctx, t.Interfaces, ctx._Implements, dt => ctx._datatype = dt);
                        }
                        ConstraintClauses(ctx, t.ConstraintClauses, ctx._ConstraintsClauses, c => ctx._typeparameterconstraintsclause = c);
                        ctx.e = ChildEos(ctx, t.Eos);
                        Members(ctx, t.Members, ctx._Members, m => ctx._classmember = m);
                        Match(ctx, t.End!.EndKeyword);
                        Match(ctx, t.End.TrailingToken);
                        ctx.End = Match(ctx, t.End.Eos);
                        return Exit(ctx);
                    }
                case XsSyntaxKind.InterfaceDeclaration:
                    {
                        var ctx = Child(Origin(Enter<XP.Interface_Context>(parent), t, at), t, at);
                        ctx.Attributes = Attributes(ctx, t.AttributeLists);
                        ctx.Modifiers = TypeModifiers(ctx, t, t.Modifiers, at);
                        ctx.I = Match(ctx, t.Keyword);
                        ctx.Namespace = TypeNamePrefix(ctx, t.NamePrefix, t.NamePrefixDot);
                        ctx.Id = ChildIdentifier(ctx, t.Identifier);
                        if (t.TypeParameterList != null)
                        {
                            ctx.TypeParameters = TypeParameters(ctx, t.TypeParameterList);
                        }
                        // ((INHERIT|COLON) Parents+=datatype)? (COMMA Parents+=datatype)*
                        var keyword = Present(t.InheritKeyword) ? t.InheritKeyword : t.ImplementsKeyword;
                        var parents = Present(t.InheritKeyword) ? t.BaseTypes : t.Interfaces;
                        if (Present(t.InheritKeyword) && Present(t.ImplementsKeyword))
                        {
                            throw Gap("interface_", "INHERIT and IMPLEMENTS");
                        }
                        if (Present(keyword))
                        {
                            if (TypeOf(keyword) != XSharpLexer.INHERIT && TypeOf(keyword) != XSharpLexer.COLON)
                            {
                                throw Gap("interface_", "parent keyword");
                            }
                            Match(ctx, keyword);
                            TypeList(ctx, parents, ctx._Parents, dt => ctx._datatype = dt);
                        }
                        ConstraintClauses(ctx, t.ConstraintClauses, ctx._ConstraintsClauses, c => ctx._typeparameterconstraintsclause = c);
                        ctx.e = ChildEos(ctx, t.Eos);
                        Members(ctx, t.Members, ctx._Members, m => ctx._classmember = m);
                        Match(ctx, t.End!.EndKeyword);
                        Match(ctx, t.End.TrailingToken);
                        ctx.End = Match(ctx, t.End.Eos);
                        return Exit(ctx);
                    }
                default:
                    throw Gap(t, "type kind");
            }
        }

        /// <summary>
        /// The <c>classModifiers</c> of a type, delegate or enum, null without modifiers: built from the declaration node, whose
        /// modifier tokens are a slot without a node of its own.
        /// </summary>
        private XP.ClassModifiersContext? TypeModifiers(ParserRuleContext parent, GreenNode declaration,
            CoreSyntax.SyntaxList<XsGreenToken> modifiers, int at)
        {
            if (modifiers.Count == 0)
            {
                return null;
            }
            return Child(Origin(TokenSet<XP.ClassModifiersContext>(parent, modifiers), declaration, at), declaration, at, XsRole.Modifiers);
        }

        /// <summary>The <c>Namespace=nameDot</c> prefix of a type name (<c>CLASS A.B.C</c>), null without one; registered by its name.</summary>
        private XP.NameDotContext? TypeNamePrefix(ParserRuleContext parent, NameSyntax? prefix, XsGreenToken? dot)
        {
            if (prefix == null)
            {
                return null;
            }
            int at = _pos;
            return Child(NameDot(parent, prefix, dot), prefix, at);
        }

        /// <summary>An identifier child of a lowered family, registered by its token.</summary>
        private XP.IdentifierContext ChildIdentifier(ParserRuleContext parent, XsGreenToken? token)
        {
            int at = _pos;
            return Child(Identifier(parent, token), token!, at);
        }

        /// <summary>A datatype child of a lowered family.</summary>
        private XP.DatatypeContext ChildDatatype(ParserRuleContext parent, TypeSyntax type)
        {
            int at = _pos;
            return Child(Datatype(parent, type), type, at);
        }

        /// <summary>The comma separated base types or interfaces of a type, each a datatype child.</summary>
        private void TypeList(ParserRuleContext parent, CoreSyntax.SeparatedSyntaxList<TypeSyntax> types, IList<XP.DatatypeContext> list,
            Action<XP.DatatypeContext> last)
        {
            for (int i = 0; i < types.Count; i++)
            {
                if (i > 0)
                {
                    Match(parent, types.GetSeparator(i - 1));
                }
                var dt = ChildDatatype(parent, types[i]!);
                last(dt);
                list.Add(dt);
            }
        }

        /// <summary>The members of a type, each a unit of its own.</summary>
        private void Members(ParserRuleContext type, CoreSyntax.SyntaxList<MemberDeclarationSyntax> members, IList<XP.ClassmemberContext> list, Action<XP.ClassmemberContext> last)
        {
            foreach (var member in members)
            {
                Unit(type, member, () => ClassMember(type, member), cm =>
                {
                    list.Add(cm);
                    last(cm);
                }, member: true);
            }
        }

        /// <summary>
        /// XSharp.g4 <c>classmember</c>, registered by its declaration: a type lowered from the new tree reads its members from
        /// there. The alternatives whose member is lowered from the new tree are lowered themselves.
        /// </summary>
        private XP.ClassmemberContext ClassMember(ParserRuleContext parent, MemberDeclarationSyntax member)
        {
            int at = _pos;
            var ctx = ClassMemberAlternative(parent, member);
            if (ctx is XP.ClsmethodContext || ctx is XP.ClsctorContext || ctx is XP.ClsdtorContext || ctx is XP.NestedClassContext
                || ctx is XP.NestedStructureContext || ctx is XP.NestedInterfaceContext || ctx is XP.NestedEnumContext
                || ctx is XP.NestedDelegateContext || ctx is XP.ClsvarsContext || ctx is XP.ClsoperatorContext || ctx is XP.NestedEventContext
                || ctx is XP.ClspropertyContext)
            {
                Origin(ctx, member, at);
            }
            // registered after its origin: the registration gives the context's side object its role
            return Child(ctx, member, at, XsRole.Member);
        }

        private XP.ClassmemberContext ClassMemberAlternative(ParserRuleContext parent, MemberDeclarationSyntax member)
        {
            switch (member)
            {
                case MethodDeclarationSyntax m:
                    {
                        var ctx = Enter<XP.ClsmethodContext>(parent);
                        ctx.Member = Method(ctx, m);
                        return Exit(ctx);
                    }
                case ConstructorDeclarationSyntax c:
                    {
                        var ctx = Enter<XP.ClsctorContext>(parent);
                        ctx.Member = Constructor(ctx, c);
                        return Exit(ctx);
                    }
                case DestructorDeclarationSyntax d:
                    {
                        var ctx = Enter<XP.ClsdtorContext>(parent);
                        ctx.Member = Destructor(ctx, d);
                        return Exit(ctx);
                    }
                case FieldDeclarationSyntax f:
                    {
                        var ctx = Enter<XP.ClsvarsContext>(parent);
                        ctx.Member = Classvars(ctx, f);
                        return Exit(ctx);
                    }
                case PropertyDeclarationSyntax p:
                    {
                        var ctx = Enter<XP.ClspropertyContext>(parent);
                        ctx.Member = Property(ctx, p);
                        return Exit(ctx);
                    }
                case VoDeclareDeclarationSyntax vd:
                    {
                        // decl=vodeclare #clsdeclare; vodeclare: DECLARE (ACCESS | ASSIGN | METHOD) (~EOS)+ eos
                        var ctx = Enter<XP.ClsdeclareContext>(parent);
                        var d = Enter<XP.VodeclareContext>(ctx);
                        Match(d, vd.DeclareKeyword);
                        Match(d, vd.Keyword);
                        foreach (var t in vd.Tokens)
                        {
                            Match(d, t);
                        }
                        Eos(d, vd.Eos);
                        ctx.decl = Exit(d);
                        return Exit(ctx);
                    }
                case OperatorDeclarationSyntax o:
                    {
                        var ctx = Enter<XP.ClsoperatorContext>(parent);
                        ctx.Member = Operator(ctx, o);
                        return Exit(ctx);
                    }
                case TypeDeclarationSyntax t when t.Kind == XsSyntaxKind.StructureDeclaration:
                    {
                        var ctx = Enter<XP.NestedStructureContext>(parent);
                        ctx.Member = (XP.Structure_Context)TypeDecl(ctx, t);
                        return Exit(ctx);
                    }
                case TypeDeclarationSyntax t when t.Kind == XsSyntaxKind.InterfaceDeclaration:
                    {
                        var ctx = Enter<XP.NestedInterfaceContext>(parent);
                        ctx.Member = (XP.Interface_Context)TypeDecl(ctx, t);
                        return Exit(ctx);
                    }
                case TypeDeclarationSyntax t:
                    {
                        var ctx = Enter<XP.NestedClassContext>(parent);
                        ctx.Member = (XP.Class_Context)TypeDecl(ctx, t);
                        return Exit(ctx);
                    }
                case EnumDeclarationSyntax en:
                    {
                        var ctx = Enter<XP.NestedEnumContext>(parent);
                        ctx.Member = Enum(ctx, en);
                        return Exit(ctx);
                    }
                case DelegateDeclarationSyntax dd:
                    {
                        var ctx = Enter<XP.NestedDelegateContext>(parent);
                        ctx.Member = Delegate(ctx, dd);
                        return Exit(ctx);
                    }
                case EventDeclarationSyntax ev:
                    {
                        var ctx = Enter<XP.NestedEventContext>(parent);
                        ctx.Member = Event(ctx, ev);
                        return Exit(ctx);
                    }
                default:
                    throw Gap(member, "class member");
            }
        }

        /// <summary>XSharp.g4 <c>classvars: (Attributes=attributes)? Modifiers=classvarModifiers Vars+=classvar (COMMA Vars+=classvar)* eos</c>.</summary>
        private XP.ClassvarsContext Classvars(ParserRuleContext parent, FieldDeclarationSyntax f)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.ClassvarsContext>(parent), f, at), f, at);
            ctx.Attributes = Attributes(ctx, f.AttributeLists);
            ctx.Modifiers = Child(Origin(TokenSet<XP.ClassvarModifiersContext>(ctx, f.Modifiers), f, at), f, at, XsRole.Modifiers);
            var decls = f.Declarators;
            for (int i = 0; i < decls.Count; i++)
            {
                if (i > 0)
                {
                    Match(ctx, decls.GetSeparator(i - 1));
                }
                // a classvar is lowered from its context (the type of the next declarator is propagated to it), registered by its
                // declarator so that the declaration finds it
                int cvAt = _pos;
                var cv = Child(Classvar(ctx, decls[i]!), decls[i]!, cvAt);
                ctx._classvar = cv;
                ctx._Vars.Add(cv);
            }
            Eos(ctx, f.Eos);
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>method: (Attributes=attributes)? (Modifiers=memberModifiers)? T=methodtype (ExplicitIface=nameDot)? Sig=signature
        /// (CLASS ClassId=identifier)? vodummyclauses end=eos StmtBlk=statementBlock (END T2=methodtype End=EOS)?</c>.
        /// </summary>
        private XP.MethodContext Method(ParserRuleContext parent, MethodDeclarationSyntax m)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.MethodContext>(parent), m, at), m, at);
            ctx.Attributes = Attributes(ctx, m.AttributeLists);
            if (m.Modifiers.Count > 0)
            {
                ctx.Modifiers = Child(Origin(TokenSet<XP.MemberModifiersContext>(ctx, m.Modifiers), m, at), m, at, XsRole.Modifiers);
            }
            var mt = Enter<XP.MethodtypeContext>(ctx);
            mt.Token = Match(mt, m.Keyword);
            ctx.T = Exit(mt);
            if (m.ExplicitInterface != null)
            {
                int ifaceAt = _pos;
                ctx.ExplicitIface = Child(ExplicitIface(ctx, m.ExplicitInterface)!, m.ExplicitInterface, ifaceAt);
            }
            ctx.Sig = Child(Origin(Signature(ctx, m.Identifier, m.TypeParameterList, m.ParameterList, m.AsKeyword, m.ReturnType, m.ConstraintClauses, m.CallingConvention, m.ExpressionBody),
                m, at), m, at, XsRole.Signature);
            if (ctx.Sig.CallingConvention != null)
            {
                Origin(ctx.Sig.CallingConvention, m, at);
            }
            ctx.ClassId = ClassClause(ctx, m.ClassKeyword, m.ClassName);
            Vodummyclauses(ctx, m.ExportKeyword, m.LocalKeyword, m.DllExportKeyword, m.DllExportName);
            ctx.end = ChildEos(ctx, m.Eos);
            ctx.StmtBlk = ChildBlock(ctx, m.Body);
            if (m.End != null)
            {
                Match(ctx, m.End.EndKeyword);
                var t2 = Enter<XP.MethodtypeContext>(ctx);
                t2.Token = Match(t2, m.End.TrailingToken);
                ctx.T2 = Exit(t2);
                ctx.End = Match(ctx, m.End.Eos);
            }
            return Exit(ctx);
        }

        /// <summary>
        /// The <c>CLASS ClassId=identifier</c> clause of a method, constructor or destructor outside its class, null without one. The
        /// name is registered by its token: a declaration lowered from the new tree reads it from there.
        /// </summary>
        private XP.IdentifierContext? ClassClause(ParserRuleContext parent, XsGreenToken? classKeyword, XsGreenToken? className)
        {
            if (!Present(classKeyword))
            {
                return null;
            }
            Match(parent, classKeyword);
            int at = _pos;
            return Child(Identifier(parent, className), className!, at);
        }

        /// <summary>
        /// XSharp.g4 <c>constructor: (Attributes)? (Modifiers=constructorModifiers)? c1=CONSTRUCTOR (ParamList=parameterList)? (AS VOID)?
        /// (CallingConvention=callingconvention)? (CLASS ClassId=identifier)? (UDCSEP ExpressionBody=expression)? end=eos (Chain=constructorchain)?
        /// StmtBlk=statementBlock (END c2=CONSTRUCTOR End=EOS)?</c>. The new tree keeps a chain call (SUPER(...) / SELF(...)) as the first
        /// statement of the body.
        /// </summary>
        private XP.ConstructorContext Constructor(ParserRuleContext parent, ConstructorDeclarationSyntax c)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.ConstructorContext>(parent), c, at), c, at);
            ctx.Attributes = Attributes(ctx, c.AttributeLists);
            if (c.Modifiers.Count > 0)
            {
                ctx.Modifiers = Child(Origin(TokenSet<XP.ConstructorModifiersContext>(ctx, c.Modifiers), c, at), c, at, XsRole.Modifiers);
            }
            ctx.c1 = Match(ctx, c.ConstructorKeyword);
            if (c.ParameterList != null)
            {
                ctx.ParamList = ParameterList(ctx, c.ParameterList);
            }
            if (Present(c.AsKeyword))
            {
                Match(ctx, c.AsKeyword);
                Match(ctx, c.VoidKeyword);
            }
            if (Present(c.CallingConvention))
            {
                int ccAt = _pos;
                var cc = Origin(Enter<XP.CallingconventionContext>(ctx), c, at);
                cc.Convention = Match(cc, c.CallingConvention);
                ctx.CallingConvention = Child(Exit(cc), c.CallingConvention!, ccAt);
            }
            ctx.ClassId = ClassClause(ctx, c.ClassKeyword, c.ClassName);
            if (c.ExpressionBody != null)
            {
                Match(ctx, c.ExpressionBody.ArrowToken);
                ctx.ExpressionBody = ChildExpr(ctx, c.ExpressionBody.Expression);
            }
            ctx.end = ChildEos(ctx, c.Eos);
            // the body node starts with the chain's statement
            int blockAt = _pos;
            int skip = 0;
            if (c.Body.Statements.Count > 0 && c.Body.Statements[0] is ExpressionStatementSyntax es && es.Expressions.Count == 1 &&
                es.Expressions[0] is InvocationExpressionSyntax inv && inv.Expression is NameExpressionSyntax callee &&
                (TypeOf(callee.Identifier) == XSharpLexer.SELF || TypeOf(callee.Identifier) == XSharpLexer.SUPER))
            {
                // constructorchain: (SELF | SUPER) LPAREN ArgList=argumentList RPAREN eos; registered by the chain's statement
                var chain = Child(Enter<XP.ConstructorchainContext>(ctx), es, blockAt);
                Match(chain, callee.Identifier);
                Match(chain, inv.OpenParenToken);
                chain.ArgList = ArgumentList(chain, inv.Arguments);
                Match(chain, inv.CloseParenToken);
                Eos(chain, es.Eos);
                ctx.Chain = Exit(chain);
                skip = 1;
            }
            ctx.StmtBlk = Child(StatementBlock(ctx, c.Body, skip), c.Body, blockAt);
            if (c.End != null)
            {
                Match(ctx, c.End.EndKeyword);
                ctx.c2 = Match(ctx, c.End.TrailingToken);
                ctx.End = Match(ctx, c.End.Eos);
            }
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>destructor: (Attributes)? (Modifiers=destructorModifiers)? d1=DESTRUCTOR (LPAREN RPAREN)? (CLASS ClassId=identifier)?
        /// (UDCSEP ExpressionBody=expression)? end=eos StmtBlk=statementBlock (END d2=DESTRUCTOR End=EOS)?</c>.
        /// </summary>
        private XP.DestructorContext Destructor(ParserRuleContext parent, DestructorDeclarationSyntax d)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.DestructorContext>(parent), d, at), d, at);
            ctx.Attributes = Attributes(ctx, d.AttributeLists);
            if (d.Modifiers.Count > 0)
            {
                ctx.Modifiers = Child(Origin(TokenSet<XP.DestructorModifiersContext>(ctx, d.Modifiers), d, at), d, at, XsRole.Modifiers);
            }
            ctx.d1 = Match(ctx, d.DestructorKeyword);
            MatchOpt(ctx, d.OpenParenToken);
            MatchOpt(ctx, d.CloseParenToken);
            ctx.ClassId = ClassClause(ctx, d.ClassKeyword, d.ClassName);
            if (d.ExpressionBody != null)
            {
                Match(ctx, d.ExpressionBody.ArrowToken);
                ctx.ExpressionBody = ChildExpr(ctx, d.ExpressionBody.Expression);
            }
            ctx.end = ChildEos(ctx, d.Eos);
            ctx.StmtBlk = ChildBlock(ctx, d.Body);
            if (d.End != null)
            {
                Match(ctx, d.End.EndKeyword);
                ctx.d2 = Match(ctx, d.End.TrailingToken);
                ctx.End = Match(ctx, d.End.Eos);
            }
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>property: (Attributes)? (Modifiers=memberModifiers)? P=PROPERTY (ExplicitIface=nameDot)? (Self=SELF | Id=identifier)
        /// (ParamList=propertyParameterList)? (AS Type=datatype)? ( Auto=AUTO (AutoAccessors+=propertyAutoAccessor)* (Op=assignoperator
        /// Initializer=expression)? end=EOS | (LineAccessors+=propertyLineAccessor)+ end=EOS | Multi=eos (Accessors+=propertyAccessor)+ END PROPERTY? EOS )</c>.
        /// </summary>
        private XP.PropertyContext Property(ParserRuleContext parent, PropertyDeclarationSyntax p)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.PropertyContext>(parent), p, at), p, at);
            ctx.Attributes = Attributes(ctx, p.AttributeLists);
            if (p.Modifiers.Count > 0)
            {
                ctx.Modifiers = Child(Origin(TokenSet<XP.MemberModifiersContext>(ctx, p.Modifiers), p, at), p, at, XsRole.Modifiers);
            }
            ctx.P = Match(ctx, p.PropertyKeyword);
            if (p.ExplicitInterface != null)
            {
                int ifaceAt = _pos;
                ctx.ExplicitIface = Child(ExplicitIface(ctx, p.ExplicitInterface)!, p.ExplicitInterface, ifaceAt);
            }
            if (TypeOf(p.Identifier) == XSharpLexer.SELF)
            {
                ctx.Self = Match(ctx, p.Identifier);
            }
            else
            {
                ctx.Id = ChildIdentifier(ctx, p.Identifier);
            }
            if (p.ParameterList != null)
            {
                // propertyParameterList: L=LBRKT (Params+=parameter (COMMA Params+=parameter)*)? R=RBRKT | L=LPAREN ... R=RPAREN
                int plAt = _pos;
                var pl = Child(Origin(Enter<XP.PropertyParameterListContext>(ctx), p.ParameterList, plAt), p.ParameterList, plAt);
                var (open, close) = p.ParameterList is BracketedParameterListSyntax bp
                    ? (bp.OpenBracketToken, bp.CloseBracketToken)
                    : (((ParameterListSyntax)p.ParameterList).OpenParenToken, ((ParameterListSyntax)p.ParameterList).CloseParenToken);
                pl.L = Match(pl, open);
                var ps = p.ParameterList.Parameters;
                for (int i = 0; i < ps.Count; i++)
                {
                    if (i > 0)
                    {
                        Match(pl, ps.GetSeparator(i - 1));
                    }
                    var pc = Parameter(pl, ps[i]!);
                    pl._parameter = pc;
                    pl._Params.Add(pc);
                }
                pl.R = Match(pl, close);
                ctx.ParamList = Exit(pl);
            }
            if (Present(p.AsKeyword))
            {
                Match(ctx, p.AsKeyword);
                ctx.Type = ChildDatatype(ctx, p.Type!);
            }
            if (Present(p.AutoKeyword))
            {
                ctx.Auto = Match(ctx, p.AutoKeyword);
                foreach (var acc in p.LineAccessors)
                {
                    int accAt = _pos;
                    var a = Child(Origin(Enter<XP.PropertyAutoAccessorContext>(ctx), acc, accAt), acc, accAt);
                    a.Attributes = Attributes(a, acc.AttributeLists);
                    if (acc.Modifiers.Count > 0)
                    {
                        a.Modifiers = Child(Origin(TokenSet<XP.AccessorModifiersContext>(a, acc.Modifiers), acc, accAt), acc, accAt, XsRole.Modifiers);
                    }
                    a.Key = Match(a, acc.Keyword);
                    Exit(a);
                    ctx._propertyAutoAccessor = a;
                    ctx._AutoAccessors.Add(a);
                }
                if (Present(p.AssignToken))
                {
                    ctx.Op = AssignOperator(ctx, p.AssignToken);
                    ctx.Initializer = ChildExpr(ctx, p.Initializer!);
                }
                ctx.end = Match(ctx, p.Eos);
                return Exit(ctx);
            }
            if (p.LineAccessors.Count > 0)
            {
                foreach (var acc in p.LineAccessors)
                {
                    int accAt = _pos;
                    var a = Child(Origin(Enter<XP.PropertyLineAccessorContext>(ctx), acc, accAt), acc, accAt);
                    a.Attributes = Attributes(a, acc.AttributeLists);
                    if (acc.Modifiers.Count > 0)
                    {
                        a.Modifiers = Child(Origin(TokenSet<XP.AccessorModifiersContext>(a, acc.Modifiers), acc, accAt), acc, accAt, XsRole.Modifiers);
                    }
                    a.Key = Match(a, acc.Keyword);
                    var exprs = acc.Expressions;
                    int key = TypeOf(acc.Keyword);
                    if (acc.ExpressionBody != null)
                    {
                        throw Gap("propertyLineAccessor", "expression body");
                    }
                    if (exprs.Count > 0)
                    {
                        if (key == XSharpLexer.GET || key == XSharpLexer.UDCSEP)
                        {
                            if (exprs.Count != 1)
                            {
                                throw Gap("propertyLineAccessor", "GET with a list");
                            }
                            a.Expr = ChildExpr(a, exprs[0]!);
                        }
                        else
                        {
                            var el = Enter<XP.ExpressionListContext>(a);
                            for (int i = 0; i < exprs.Count; i++)
                            {
                                if (i > 0)
                                {
                                    Match(el, exprs.GetSeparator(i - 1));
                                }
                                var e = Expr(el, exprs[i]!);
                                el._expression = e;
                                el._Exprs.Add(e);
                            }
                            a.ExprList = Child(Exit(el), acc, accAt, XsRole.ExpressionList);
                        }
                    }
                    Exit(a);
                    ctx._propertyLineAccessor = a;
                    ctx._LineAccessors.Add(a);
                }
                ctx.end = Match(ctx, p.Eos);
                return Exit(ctx);
            }
            ctx.Multi = ChildEos(ctx, p.Eos);
            foreach (var acc in p.Accessors)
            {
                int accAt = _pos;
                var a = Child(Origin(Enter<XP.PropertyAccessorContext>(ctx), acc, accAt), acc, accAt);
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
                }
                else
                {
                    a.end = Eos(a, acc.Eos);
                    a.StmtBlk = ChildBlock(a, acc.Body!);
                    if (acc.End == null)
                    {
                        throw Gap("propertyAccessor", "no END");
                    }
                    Match(a, acc.End.EndKeyword);
                    a.Key2 = MatchOpt(a, acc.End.TrailingToken);
                    a.end = ChildEos(a, acc.End.Eos);
                    Exit(a);
                    ctx._propertyAccessor = a;
                    ctx._Accessors.Add(a);
                    continue;
                }
                if (Present(acc.Eos))
                {
                    a.end = ChildEos(a, acc.Eos!);
                }
                Exit(a);
                ctx._propertyAccessor = a;
                ctx._Accessors.Add(a);
            }
            if (p.End == null)
            {
                throw Gap("property", "no END");
            }
            Match(ctx, p.End.EndKeyword);
            MatchOpt(ctx, p.End.TrailingToken);
            Match(ctx, p.End.Eos);
            return Exit(ctx);
        }
    }
}
