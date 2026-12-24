//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable

using System.Collections.Generic;
using Antlr4.Runtime;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XP = LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;
using XS = XSharp.Syntax;
using XsNode = XSharp.Syntax.Bridge.XsNode;
using XsOrigin = XSharp.Syntax.Bridge.XsOrigin;
using XsRole = XSharp.Syntax.Bridge.XsRole;

namespace Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax
{
    using Microsoft.CodeAnalysis.Syntax.InternalSyntax;

    /// <summary>
    /// The runtime dialects' versions of the families lowered from the new parser's tree (see
    /// <see cref="XSharpTreeTransformationCore"/>): the method of the context-based override, line for line, with the reads moved
    /// to the X# node.
    /// </summary>
    internal partial class XSharpTreeTransformationRT
    {
        #region Simple statements

        protected override void LowerJump(XsNode n)
        {
            var o = n.Origin;
            JumpParts(o, out var keyword, out var expression, out var eos);
            if (o.Token(keyword).Type == XP.BREAK)
            {
                ArgumentListSyntax args;
                n.SetSequencePoint(o.Node(eos));
                var exprContext = o.NodeOpt(expression);
                if (exprContext != null)
                    args = MakeArgumentList(MakeArgument(exprContext.Get<ExpressionSyntax>()));
                else
                    args = MakeArgumentList(MakeArgument(GenerateNIL()));
                var expr = CreateObject(GenerateQualifiedName(_wrappedExceptionType), args);
                n.Put(_syntaxFactory.ThrowStatement(attributeLists: default,
                    SyntaxFactory.MakeToken(SyntaxKind.ThrowKeyword),
                    expr,
                        SyntaxFactory.SemicolonToken));
            }
            else
            {
                base.LowerJump(n);
            }
        }

        protected override void LowerQout(XsNode n)
        {
            var o = n.Origin;
            var q = o.Red<XS.QoutStatementSyntax>();
            var exprs = QoutExpressions(o, q);
            // Simply generate call to Functions.QOut or QQOut
            // and pass list of expressions as argument
            ArgumentSyntax arg;
            string methodName;
            n.SetSequencePoint(o.Node(q.Eos));
            if (o.Token(q.QuestionToken).Type == XP.QQMARK)
                methodName = XSharpQualifiedFunctionNames.QQout;
            else
                methodName = XSharpQualifiedFunctionNames.Qout;
            ArgumentListSyntax args;
            if (exprs.Count > 0)
            {
                var al = new List<ArgumentSyntax>();
                foreach (var eCtx in exprs)
                {
                    arg = MakeArgument(eCtx.Get<ExpressionSyntax>());
                    al.Add(arg);
                }
                args = MakeArgumentList(al.ToArray());
            }
            else
            {
                args = EmptyArgumentList();
            }
            var call = GenerateMethodCall(methodName, args, true);
            n.Put(GenerateExpressionStatement(call, n));
            return;
        }

        protected override void LowerReturn(XsNode n)
        {
            var o = n.Origin;
            var r = o.Red<XS.ReturnStatementSyntax>();
            n.SetSequencePoint(o.Node(r.Eos));
            if (IsInLambdaOrCodeBlock(n) || (IsScript && CurrentMember == null))
            {
                base.LowerReturn(n);
                return;
            }

            var exprContext = ReturnExpression(o, r, out var isVoid);
            var expr = exprContext?.CsNode as ExpressionSyntax;
            // when / vo9 is enabled then add missing Expression
            var ent = CurrentMember;
            ErrorCode errcode = (ErrorCode)0;

            if (ent != null)
            {
                // INIT and AXIT methods can not return values
                // Allow RETURN VOID
                if (isVoid && !ent.Data.MustBeVoid)
                {
                    expr = GenerateLiteral(0);
                    errcode = ErrorCode.WRN_MissingReturnValue;
                }
                if (expr == null && HasOptionAt(CompilerOption.AllowMissingReturns, n) && !ent.Data.MustBeVoid)
                {
                    if (ent is XP.PropertyAccessorContext pac && pac.Key.Type == XSharpLexer.GET)
                    {
                        errcode = ErrorCode.WRN_MissingReturnValue;
                    }
                    else if (_options.Dialect != XSharpDialect.FoxPro)
                    {
                        errcode = ErrorCode.WRN_MissingReturnValue;
                    }
                    if (ent is XP.IMemberWithBodyContext ientbody)
                    {
                        TypeSyntax dataType;
                        if (ent.Data.HasMissingReturnType)
                        {
                            dataType = _getMissingType();
                        }
                        else
                        {
                            if (ientbody.ReturnType != null)
                                dataType = ientbody.ReturnType.Get<TypeSyntax>();
                            else
                                dataType = _getMissingType();
                        }
                        // calculate a new return value with a warning
                        if (_options.Dialect == XSharpDialect.FoxPro && dataType.IsUsualType())
                        {
                            expr = GenerateLiteral(true);
                        }
                        else
                        {
                            expr = GetReturnExpression(dataType);
                        }
                    }
                }
                if (ent.Data.MustBeVoid && expr != null)
                {
                    // we cannot simply create an expression statement. Some expressions are not allowed as statement
                    // for example
                    // RETURN SELF:Field
                    // We change that to
                    // VAR Xs$Return := SELF:Field
                    // RETURN

                    if (ent.Data.IsInitAxit && IsSelfPrimary(exprContext))
                    {
                        // allow return SELF and ignore SELF
                        n.Put(GenerateReturn(null));
                    }
                    else
                    {
                        errcode = ErrorCode.WRN_NoReturnValueAllowed;
                        if (ExpressionLiteralToken(exprContext) == null) // no  literal so we must evaluate the expression
                        {
                            StatementSyntax stmt;
                            if (expr.Kind == SyntaxKind.InvocationExpression)
                            {
                                stmt = GenerateExpressionStatement(expr, exprContext, false);
                            }
                            else
                            {
                                var declstmt = GenerateReturnVar(_impliedType, expr);
                                declstmt.XGenerated = true;
                                declstmt.XNode = n.LinkTarget();
                                stmt = declstmt;
                            }
                            var retstmt = GenerateReturn(null);
                            retstmt.XNode = n.LinkTarget();
                            var block = MakeBlock(MakeList<StatementSyntax>(stmt, retstmt));
                            n.Put(block);
                        }
                        else
                        {
                            var stmt = GenerateReturn(null);
                            stmt.XNode = n.LinkTarget();
                            n.Put(stmt);
                        }
                    }
                }
                else
                {
                    var stmt = GenerateReturn(expr);
                    stmt.XNode = n.LinkTarget();
                    n.Put(stmt);
                }
                if ((int)errcode != 0)
                {
                    var stmt = n.CsNode as StatementSyntax;
                    stmt = stmt.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(errcode));
                    stmt.XNode = n.LinkTarget();
                    n.Put(stmt);
                }
            }
        }

        #endregion

        #region Blocks

        private void LowerSeq(XsNode n)
        {
            var o = n.Origin;
            var sq = o.Red<XS.SequenceStatementSyntax>();
            n.SetSequencePoint(o.Node(sq.Eos));
            var stmts = _pool.Allocate<StatementSyntax>();
            var call = GenerateMethodCall(XSharpQualifiedFunctionNames.EnterSequence, true);
            stmts.Add(GenerateExpressionStatement(call, n, true));
            stmts.Add(MakeBlock(o.Node(sq.Block).Get<BlockSyntax>()));
            var tryBlock = MakeBlock(stmts);
            stmts.Clear();
            call = GenerateMethodCall(XSharpQualifiedFunctionNames.ExitSequence, true);
            stmts.Add(GenerateExpressionStatement(call, n, true));
            var finBlock = sq.Finally == null ? null : o.Node(sq.Finally.Block);
            if (finBlock != null)
            {
                finBlock.Start = o.Token(sq.Finally.FinallyKeyword);
            }
            var innerTry = _syntaxFactory.TryStatement(
                attributeLists: default,
                SyntaxFactory.MakeToken(SyntaxKind.TryKeyword),
                 tryBlock,
                 catches: default,
                 _syntaxFactory.FinallyClause(SyntaxFactory.MakeToken(SyntaxKind.FinallyKeyword),
                     MakeBlock(stmts)));
            stmts.Clear();
            stmts.Add(innerTry);
            tryBlock = MakeBlock(stmts);
            stmts.Clear();
            CatchClauseSyntax catchClause;
            FinallyClauseSyntax finallyClause = null;
            if (sq.Recover != null)
            {
                catchClause = o.Node(sq.Recover).Get<CatchClauseSyntax>();
            }
            else
            {
                // generate a default catch block
                // the code inside generateRecoverBlock
                // also takes care of compiler option /vo17
                var emptyStmt = GenerateEmptyStatement();
                catchClause = generateRecoverBlock(n, MakeBlock(emptyStmt), null);
            }
            if (finBlock != null)
            {
                finallyClause = _syntaxFactory.FinallyClause(
                 SyntaxFactory.MakeToken(SyntaxKind.FinallyKeyword),
                 finBlock.Get<BlockSyntax>());
            }
            StatementSyntax outerTry = _syntaxFactory.TryStatement(
                  attributeLists: default,
                  SyntaxFactory.MakeToken(SyntaxKind.TryKeyword),
                  tryBlock,
                  catchClause,
                  finallyClause);
            n.Put(outerTry);
            _pool.Free(stmts);
        }

        private void LowerRecover(XsNode n)
        {
            var o = n.Origin;
            var rc = o.Red<XS.RecoverClauseSyntax>();
            var id = o.Token(rc.Identifier) != null ? o.Node(rc.Identifier, rc.Identifier) : null;
            var catchClause = generateRecoverBlock(n, o.Node(rc.Block).Get<BlockSyntax>(), id);
            n.SetSequencePoint(o.Node(rc.Eos));
            n.Put(catchClause);
        }

        #endregion

        #region Parameters

        /// <summary>The parameters, each first with its default value encoded (<see cref="VisitParameter"/>, see ExitParameterList).</summary>
        protected override void LowerParameterList(XsNode n)
        {
            var o = n.Origin;
            foreach (var p in o.Red<XS.ParameterListSyntax>().Parameters)
            {
                // VisitParameter reads CurrentMember and infers the default's type from the expression contexts
                VisitParameter((XP.ParameterContext)o.Node(p).Context);
            }
            base.LowerParameterList(n);
        }

        #endregion

        #region Alias and macro

        /// <summary>The alias form inside an aliased expression.</summary>
        private static XP.AliasExpressionContext AliasExpressionPart(XP.AliasedExpressionContext context)
            => context.XsOrigin != null ? context.XsOrigin.Own<XP.AliasExpressionContext>(XsRole.Value) : context.Expr;

        /// <summary>
        /// The parts of ALIAS->NAME (Alias), (AREA)->NAME (Area), FIELD->NAME (neither) and FIELD->ALIAS->NAME, whose right side in
        /// the new tree is ALIAS->NAME.
        /// </summary>
        private static (XP.IdentifierContext Alias, XP.IdentifierContext Area, XP.IdentifierContext Field) AliasedFieldParts(XP.AliasedFieldContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.Alias, context.Area, context.Field);
            }
            var b = o.Red<XS.BinaryExpressionSyntax>();
            if (b.Right is XS.BinaryExpressionSyntax inner)
            {
                return (AliasIdentifier(o, inner.Left), null, AliasIdentifier(o, inner.Right));
            }
            var field = AliasIdentifier(o, b.Right);
            if (b.Left is XS.ParenthesizedExpressionSyntax p)
            {
                return (null, AliasIdentifier(o, p.Expressions[0]), field);
            }
            bool isField = o.Token(((XS.NameExpressionSyntax)b.Left).Identifier).Type == XP.FIELD;
            return (isField ? null : AliasIdentifier(o, b.Left), null, field);
        }

        /// <summary>The parts of the same forms with ->&amp;expression; FIELD->&amp;expression has FIELD as its Alias.</summary>
        private static (XP.IdentifierContext Alias, XP.IdentifierContext Area, XP.ExpressionContext Field) AliasedFieldLateParts(XP.AliasedFieldLateContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.Alias, context.Area, context.Field);
            }
            var b = o.Red<XS.BinaryExpressionSyntax>();
            if (b.Right is XS.BinaryExpressionSyntax inner)
            {
                return (AliasIdentifier(o, inner.Left), null, LateField(o, inner.Right));
            }
            return b.Left is XS.ParenthesizedExpressionSyntax p
                ? (null, AliasIdentifier(o, p.Expressions[0]), LateField(o, b.Right))
                : (AliasIdentifier(o, b.Left), null, LateField(o, b.Right));
        }

        /// <summary>
        /// The parts of ALIAS->expression (Id) and (expression)->expression (Alias). Parentheses around the right side belong to the
        /// alias expression.
        /// </summary>
        private static (XP.IdentifierContext Id, XP.ExpressionContext Alias, XP.ExpressionContext Expr) AliasedExprParts(XP.AliasedExprContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.Id, context.Alias, context.Expr);
            }
            var b = o.Red<XS.BinaryExpressionSyntax>();
            var right = o.Context<XP.ExpressionContext>(b.Right is XS.ParenthesizedExpressionSyntax { Expressions.Count: 1 } r ? r.Expressions[0] : b.Right);
            return b.Left is XS.ParenthesizedExpressionSyntax p
                ? (null, o.Context<XP.ExpressionContext>(p.Expressions[0]), right)
                : (AliasIdentifier(o, b.Left), null, right);
        }

        private static XP.IdentifierContext AliasIdentifier(XsOrigin o, Microsoft.CodeAnalysis.SyntaxNode name)
            => o.Context<XP.IdentifierContext>(((XS.NameExpressionSyntax)name).Identifier, XsRole.Identifier);

        private static XP.ExpressionContext LateField(XsOrigin o, Microsoft.CodeAnalysis.SyntaxNode macro)
            => o.Context<XP.ExpressionContext>(((XS.UnaryExpressionSyntax)macro).Operand);

        /// <summary>The expression of &amp;(expression).</summary>
        private static XP.ExpressionContext MacroPart(XP.MacroContext context)
        {
            var o = context.XsOrigin;
            return o == null ? context.Expr
                : o.Context<XP.ExpressionContext>(((XS.ParenthesizedExpressionSyntax)o.Red<XS.UnaryExpressionSyntax>().Operand).Expressions[0]);
        }

        /// <summary>The name of &amp;name.</summary>
        private static XP.IdentifierNameContext MacroNamePart(XP.MacroNameContext context)
        {
            var o = context.XsOrigin;
            return o == null ? context.Name
                : o.Context<XP.IdentifierNameContext>(((XS.NameExpressionSyntax)o.Red<XS.UnaryExpressionSyntax>().Operand).Identifier, XsRole.Name);
        }

        #endregion

        #region FoxPro statements

        /// <summary>The variables of the FoxPro form of a file wide PUBLIC: empty for the other forms.</summary>
        internal static IList<XP.FoxmemvarContext> FilewideFoxVars(XP.FilewidevarContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return context._FoxVars;
            }
            var vars = new List<XP.FoxmemvarContext>();
            if (o.Red<Microsoft.CodeAnalysis.SyntaxNode>() is XS.FoxFileWideVariableDeclarationSyntax f)
            {
                foreach (var v in f.Variables)
                {
                    vars.Add(o.Context<XP.FoxmemvarContext>(v));
                }
            }
            return vars;
        }

        /// <summary>
        /// The parts of a FoxPro memory variable (also of a file wide PUBLIC); T is the keyword of the declaration it belongs to and
        /// XT the type declaration (null without one).
        /// </summary>
        internal static (IToken T, IToken Amp, XP.VaridentifierNameContext Id, XP.ExpressionContext Expression, XP.FoxtypedeclContext XT) FoxmemvarParts(XP.FoxmemvarContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.T, context.Amp, context.Id, context.Expression, context.XT);
            }
            var v = o.Red<XS.FoxMemvarSyntax>();
            return (((XSharpParserRuleContext)context.Parent).XsOrigin.FirstToken,
                o.Token(v.AmpToken),
                o.Own<XP.VaridentifierNameContext>(XsRole.Name),
                o.ContextOpt<XP.ExpressionContext>(v.Initializer),
                o.ContextOpt<XP.FoxtypedeclContext>(v.TypeDecl));
        }

        /// <summary>The keyword, the variables and the end of a FoxPro MEMVAR, PARAMETERS, PRIVATE or PUBLIC statement.</summary>
        internal static (IToken T, IList<XP.FoxmemvarContext> Vars, XP.EosContext End) FoxmemvardeclParts(XP.FoxmemvardeclContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.T, context._FoxVars, context.end);
            }
            var s = o.Red<XS.FoxMemvarDeclarationStatementSyntax>();
            var vars = new List<XP.FoxmemvarContext>();
            foreach (var v in s.Variables)
            {
                vars.Add(o.Context<XP.FoxmemvarContext>(v));
            }
            return (o.Token(s.Keyword), vars, o.Context<XP.EosContext>(s.Eos));
        }

        /// <summary>The keyword (LPARAMETERS), the parameters and the end of an LPARAMETERS statement.</summary>
        internal static (IToken T, IList<XP.FoxlparameterContext> Parameters, XP.EosContext End) FoxlparametersParts(XP.FoxlparametersContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.T, context._LParameters, context.end);
            }
            var s = o.Red<XS.FoxLParametersStatementSyntax>();
            var ps = new List<XP.FoxlparameterContext>();
            foreach (var p in s.Parameters)
            {
                ps.Add(o.Context<XP.FoxlparameterContext>(p));
            }
            return (o.Token(s.Keyword), ps, o.Context<XP.EosContext>(s.Eos));
        }

        /// <summary>The keyword of the statement, the name and the type declaration (null without one) of an LPARAMETERS parameter.</summary>
        internal static (IToken T, XP.VaridentifierNameContext Name, XP.FoxtypedeclContext XT) FoxlparameterParts(XP.FoxlparameterContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.T, context.Name, context.XT);
            }
            var p = o.Red<XS.FoxMemvarSyntax>();
            return (((XSharpParserRuleContext)context.Parent).XsOrigin.FirstToken,
                o.Own<XP.VaridentifierNameContext>(XsRole.Name),
                o.ContextOpt<XP.FoxtypedeclContext>(p.TypeDecl));
        }

        /// <summary>The variables and the end of a DIMENSION, DECLARE, LOCAL ARRAY or PUBLIC ARRAY statement.</summary>
        internal static (IList<XP.FoxdimvarContext> Vars, XP.EosContext End) FoxdimvardeclParts(XP.FoxdimvardeclContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context._DimVars, context.end);
            }
            var s = o.Red<XS.FoxDimensionStatementSyntax>();
            var vars = new List<XP.FoxdimvarContext>();
            foreach (var v in s.Variables)
            {
                vars.Add(o.Context<XP.FoxdimvarContext>(v));
            }
            return (vars, o.Context<XP.EosContext>(s.Eos));
        }

        /// <summary>
        /// The parts of a dimensioned variable: the keyword of the statement, either the name (with the ampersand of a name at
        /// runtime) or the expression of <c>DIMENSION this.Field(10)</c>, and the dimensions.
        /// </summary>
        internal static (IToken T, IToken Amp, XP.VaridentifierNameContext Id, XP.ExpressionContext Expr, IList<XP.ExpressionContext> Dims) FoxdimvarParts(XP.FoxdimvarContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.T, context.Amp, context.Id, context.Expr, context._Dims);
            }
            var v = o.Red<XS.FoxDimVarSyntax>();
            var dims = new List<XP.ExpressionContext>();
            foreach (var d in v.Dimensions)
            {
                dims.Add(o.Context<XP.ExpressionContext>(d.Expression!));
            }
            return (((XSharpParserRuleContext)context.Parent).XsOrigin.FirstToken,
                o.Token(v.AmpToken),
                v.Expression == null ? o.Own<XP.VaridentifierNameContext>(XsRole.Name) : null,
                o.ContextOpt<XP.ExpressionContext>(v.Expression),
                dims);
        }

        /// <summary>The AS keyword and the type of a FoxPro type declaration.</summary>
        internal static (IToken As, XP.DatatypeContext Type) FoxtypedeclParts(XP.FoxtypedeclContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.As, context.Type);
            }
            var d = o.Red<XS.FoxTypeDeclSyntax>();
            return (o.Token(d.AsKeyword), o.Context<XP.DatatypeContext>(d.Type));
        }

        /// <summary>The expression of a FoxPro <c>= expression</c> statement, as a list of one.</summary>
        protected static IList<XP.ExpressionContext> FoxexpressionStmtExprs(XP.FoxexpressionStmtContext context)
            => context.XsOrigin != null
                ? new List<XP.ExpressionContext> { context.XsOrigin.Context<XP.ExpressionContext>(context.XsOrigin.Red<XS.FoxExpressionStatementSyntax>().Expression) }
                : context._Exprs;

        /// <summary>The backslash token (<c>\</c> or <c>\\</c>) and the text of a FoxPro text output statement.</summary>
        protected static (IToken B, IToken String) FoxtextoutParts(XP.FoxtextoutStmtContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.B, context.String);
            }
            var s = o.Red<XS.FoxTextOutStatementSyntax>();
            return (o.Token(s.BackslashToken), o.Token(s.Text));
        }

        /// <summary>The declaration of a FoxPro declaration statement: from the node (role Declaration) or the context.</summary>
        protected static T FoxDeclPart<T>(XSharpParserRuleContext stmt, T decl) where T : XSharpParserRuleContext
            => stmt.XsOrigin != null ? stmt.XsOrigin.Own<T>(XsRole.Declaration) : decl;

        #endregion

        #region FoxPro DECLARE DLL and class members

        /// <summary>The parts of a FoxPro DECLARE DLL; the type, the extension and the alias are null without one.</summary>
        internal static (XP.AttributesContext Attributes, XP.FuncprocModifiersContext Modifiers, XP.DatatypeContext Type, XP.IdentifierContext Id,
            XP.IdentifierContext Dll, XP.IdentifierStringContext Extension, XP.IdentifierContext Alias, IList<XP.FoxdllparamContext> Params) FoxdllParts(XP.FoxdllContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.Attributes, context.Modifiers, context.Type, context.Id, context.Dll, context.Extension, context.Alias, context._Params);
            }
            var d = o.Red<XS.FoxDllDeclarationSyntax>();
            var ps = new List<XP.FoxdllparamContext>();
            foreach (var p in d.Parameters)
            {
                ps.Add(o.Context<XP.FoxdllparamContext>(p));
            }
            return (o.Attributes<XP.AttributesContext>(d.AttributeLists),
                d.Modifiers.Count > 0 ? o.Own<XP.FuncprocModifiersContext>(XsRole.Modifiers) : null,
                o.ContextOpt<XP.DatatypeContext>(d.ReturnType),
                o.Context<XP.IdentifierContext>(d.Identifier),
                o.Context<XP.IdentifierContext>(d.DllName),
                o.Token(d.ExtensionDot) != null ? o.Context<XP.IdentifierStringContext>(d.Extension) : null,
                o.Token(d.AsKeyword) != null ? o.Context<XP.IdentifierContext>(d.Alias) : null,
                ps);
        }

        /// <summary>The attributes, the type, the @ of a parameter by reference and the name (null without one) of a DECLARE DLL parameter.</summary>
        internal static (XP.AttributesContext Attributes, XP.DatatypeContext Type, IToken Address, XP.IdentifierContext Name) FoxdllparamParts(XP.FoxdllparamContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.Attributes, context.Type, context.Address, context.Name);
            }
            var p = o.Red<XS.FoxDllParameterSyntax>();
            return (o.Attributes<XP.AttributesContext>(p.AttributeLists),
                o.Context<XP.DatatypeContext>(p.Type),
                o.Token(p.AddressToken),
                o.Token(p.Identifier) != null ? o.Context<XP.IdentifierContext>(p.Identifier) : null);
        }

        /// <summary>The member of a FoxPro class member context (foxclsvars, foxclsfield, foxaddobject): from the node (role Node) or the context.</summary>
        protected static T FoxMemberPart<T>(XSharpParserRuleContext context, T member) where T : XSharpParserRuleContext
            => context.XsOrigin != null ? context.XsOrigin.Own<T>(XsRole.Node) : member;

        /// <summary>The parts of a FoxPro property or field list (<c>[FIELD] a, b AS INT</c>); the type is null without one.</summary>
        internal static (XP.AttributesContext Attributes, XP.ClassvarModifiersContext Modifiers, IToken Fld, IList<XP.IdentifierContext> Vars,
            XP.DatatypeContext DataType, XP.EosContext End) FoxclassvarsParts(XP.FoxclassvarsContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.Attributes, context.Modifiers, context.Fld, context._Vars, context.DataType, context.end);
            }
            var v = o.Red<XS.FoxClassVarsSyntax>();
            var vars = new List<XP.IdentifierContext>();
            foreach (var id in v.Identifiers)
            {
                vars.Add(o.Context<XP.IdentifierContext>(id.Identifier));
            }
            return (o.Attributes<XP.AttributesContext>(v.AttributeLists),
                v.Modifiers.Count > 0 ? o.Own<XP.ClassvarModifiersContext>(XsRole.Modifiers) : null,
                o.Token(v.FieldKeyword),
                vars,
                o.ContextOpt<XP.DatatypeContext>(v.Type),
                o.Context<XP.EosContext>(v.Eos));
        }

        /// <summary>The parts of a FoxPro property or field with a value (<c>[FIELD] a = 1 AS INT</c>); the type is null without one.</summary>
        internal static (XP.AttributesContext Attributes, XP.ClassvarModifiersContext Modifiers, IToken Fld, XP.FoxfieldinitializerContext Initializer,
            XP.DatatypeContext DataType, XP.EosContext End) FoxfieldParts(XP.FoxfieldContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.Attributes, context.Modifiers, context.Fld, context.Initializer, context.DataType, context.end);
            }
            var f = o.Red<XS.FoxFieldSyntax>();
            return (o.Attributes<XP.AttributesContext>(f.AttributeLists),
                f.Modifiers.Count > 0 ? o.Own<XP.ClassvarModifiersContext>(XsRole.Modifiers) : null,
                o.Token(f.FieldKeyword),
                o.Context<XP.FoxfieldinitializerContext>(f.Initializer),
                o.ContextOpt<XP.DatatypeContext>(f.Type),
                o.Context<XP.EosContext>(f.Eos));
        }

        /// <summary>The name and the value of a FoxPro field initializer (<c>Name = value</c>).</summary>
        internal static (XP.NameContext Name, XP.ExpressionContext Expr) FoxfieldinitializerParts(XP.FoxfieldinitializerContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.Name, context.Expr);
            }
            var f = o.Red<XS.FoxFieldInitializerSyntax>();
            return (o.Context<XP.NameContext>(f.Name, XsRole.Name), o.Context<XP.ExpressionContext>(f.Value));
        }

        /// <summary>The parts of ADD OBJECT; NOINIT and WITH are null without them.</summary>
        internal static (XP.AttributesContext Attributes, XP.ClassvarModifiersContext Modifiers, XP.IdentifierContext Id, XP.DatatypeContext Type,
            IToken NoInit, IToken W, IList<XP.FoxfieldinitializerContext> FieldsInits, XP.EosContext End) FoxaddobjectclauseParts(XP.FoxaddobjectclauseContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.Attributes, context.Modifiers, context.Id, context.Type, context.NoInit, context.W, context._FieldsInits, context.end);
            }
            var a = o.Red<XS.FoxAddObjectSyntax>();
            var inits = new List<XP.FoxfieldinitializerContext>();
            foreach (var i in a.Initializers)
            {
                inits.Add(o.Context<XP.FoxfieldinitializerContext>(i));
            }
            return (o.Attributes<XP.AttributesContext>(a.AttributeLists),
                a.Modifiers.Count > 0 ? o.Own<XP.ClassvarModifiersContext>(XsRole.Modifiers) : null,
                o.Context<XP.IdentifierContext>(a.Identifier),
                o.Context<XP.DatatypeContext>(a.Type),
                o.Token(a.NoInitKeyword),
                o.Token(a.WithKeyword),
                inits,
                o.Context<XP.EosContext>(a.Eos));
        }

        /// <summary>The type, EXCLUDE (null without it) and the library expression (null without IN) of a FoxPro IMPLEMENTS clause.</summary>
        internal static (XP.DatatypeContext Type, IToken Excl, XP.ExpressionContext Library) FoximplementsclauseParts(XP.FoximplementsclauseContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.Type, context.Excl, context.Library);
            }
            var i = o.Red<XS.FoxImplementsSyntax>();
            return (o.Context<XP.DatatypeContext>(i.Type), o.Token(i.ExcludeKeyword), o.ContextOpt<XP.ExpressionContext>(i.Library));
        }

        /// <summary>The parts of a FoxPro DEFINE CLASS; the namespace, the type parameters and the base type are null without them.</summary>
        internal static (XP.AttributesContext Attributes, XP.ClassModifiersContext Modifiers, XP.NameDotContext Namespace, XP.IdentifierContext Id,
            XP.TypeparametersContext TypeParameters, XP.DatatypeContext BaseType, IList<XP.TypeparameterconstraintsclauseContext> Constraints,
            IList<XP.FoxclassmemberContext> Members, IToken OlePublic) FoxclassParts(XP.FoxclassContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.Attributes, context.Modifiers, context.Namespace, context.Id, context.TypeParameters, context.BaseType,
                    context._ConstraintsClauses, context._Members, context.OLEPUBLIC()?.Symbol);
            }
            var c = o.Red<XS.FoxClassDeclarationSyntax>();
            var constraints = new List<XP.TypeparameterconstraintsclauseContext>();
            foreach (var cc in c.ConstraintClauses)
            {
                constraints.Add(o.Context<XP.TypeparameterconstraintsclauseContext>(cc));
            }
            var members = new List<XP.FoxclassmemberContext>();
            foreach (var m in c.Members)
            {
                members.Add(o.Context<XP.FoxclassmemberContext>(m, XsRole.Member));
            }
            return (o.Attributes<XP.AttributesContext>(c.AttributeLists),
                c.Modifiers.Count > 0 ? o.Own<XP.ClassModifiersContext>(XsRole.Modifiers) : null,
                o.ContextOpt<XP.NameDotContext>(c.NamePrefix),
                o.Context<XP.IdentifierContext>(c.Identifier),
                o.ContextOpt<XP.TypeparametersContext>(c.TypeParameterList),
                o.Token(c.AsKeyword) != null ? o.Context<XP.DatatypeContext>(c.BaseType) : null,
                constraints,
                members,
                o.Token(c.OlePublicKeyword));
        }

        /// <summary>The parts of a FoxPro method (<see cref="XSharpTreeTransformationCore.MemberParts"/>), from the node or the context.</summary>
        protected static MemberParts FoxmethodParts(XP.FoxmethodContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return MemberParts.Of(context);
            }
            var m = o.Red<XS.FoxMethodSyntax>();
            var body = o.Context<XP.StatementBlockContext>(m.Body);
            var parts = new MemberParts
            {
                Keyword = o.Token(m.Keyword),
                Attributes = o.Attributes<XP.AttributesContext>(m.AttributeLists),
                End = o.Context<XP.EosContext>(m.Eos),
                StmtBlk = body,
                StatementCount = body._Stmts.Count,
            };
            if (m.Modifiers.Count > 0)
            {
                parts.Modifiers = o.Own<XP.MemberModifiersContext>(XsRole.Modifiers);
                parts.ModifierTokens = ModifierTokens(o);
            }
            return WithSignature(parts, o);
        }

        /// <summary>The keyword, HELPSTRING, THISACCESS and the end tokens (ENDFUNC/ENDPROC or the kind after END) of a FoxPro method; null without them.</summary>
        internal static (IToken Keyword, IToken HelpString, IToken ThisAccess, IToken T1, IToken T2) FoxmethodClauses(XP.FoxmethodContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.T.Token, context.HelpString, context.ThisAccess, context.T1, context.T2?.Token);
            }
            var m = o.Red<XS.FoxMethodSyntax>();
            var kind = o.Token(m.EndKind);
            return (o.Token(m.Keyword), o.Token(m.HelpStringKeyword), o.Token(m.ThisAccessKeyword), kind == null ? o.Token(m.EndKeyword) : null, kind);
        }

        #endregion

        #region XBase++ classes

        /// <summary>The tokens of a modifier list context (<c>xppclassModifiers</c>, <c>xppmemberModifiers</c>): from the node or the context.</summary>
        internal static IList<IToken> XppModifierTokens(XSharpParserRuleContext modifiers, IList<IToken> tokens)
            => modifiers?.XsOrigin != null ? ModifierTokens(modifiers.XsOrigin) : tokens;

        /// <summary>The ACCESS and ASSIGN tokens of an <c>xppaccessors</c> context: from the node or the context.</summary>
        internal static IList<IToken> XppAccessorTokens(XP.XppaccessorsContext context)
        {
            var o = context?.XsOrigin;
            if (o == null)
            {
                return context?._Tokens;
            }
            var accessors = o.Red<Microsoft.CodeAnalysis.SyntaxNode>() switch
            {
                XS.XppPropertyDeclarationSyntax p => p.Accessors,
                XS.XppInlineMethodSyntax im => im.Accessors,
                XS.XppMethodSyntax m => m.Accessors,
                var n => throw new System.InvalidOperationException("no accessors in " + n.GetType().Name),
            };
            var tokens = new List<IToken>(accessors.Count);
            foreach (var a in accessors)
            {
                tokens.Add(o.Token(a));
            }
            return tokens;
        }

        /// <summary>The parts of an XBase++ CLASS; the modifier tokens, FROM and the type parameters are null without them.</summary>
        internal static (XP.AttributesContext Attributes, XP.XppclassModifiersContext Modifiers, IList<IToken> ModifierTokens, IToken Keyword,
            XP.IdentifierContext Id, XP.TypeparametersContext TypeParameters, IToken From, IList<XP.DatatypeContext> BaseTypes,
            IList<XP.DatatypeContext> Implements, IList<XP.TypeparameterconstraintsclauseContext> Constraints, XP.EosContext End) XppclassParts(XP.XppclassContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.Attributes, context.Modifiers, context.Modifiers?._Tokens, context.C, context.Id, context.TypeParameters, context.From,
                    context._BaseTypes, context._Implements, context._ConstraintsClauses, context.e);
            }
            var c = o.Red<XS.XppClassDeclarationSyntax>();
            var baseTypes = new List<XP.DatatypeContext>();
            foreach (var t in c.BaseTypes)
            {
                baseTypes.Add(o.Context<XP.DatatypeContext>(t));
            }
            var implements = new List<XP.DatatypeContext>();
            foreach (var t in c.Interfaces)
            {
                implements.Add(o.Context<XP.DatatypeContext>(t));
            }
            var constraints = new List<XP.TypeparameterconstraintsclauseContext>();
            foreach (var cc in c.ConstraintClauses)
            {
                constraints.Add(o.Context<XP.TypeparameterconstraintsclauseContext>(cc));
            }
            return (o.Attributes<XP.AttributesContext>(c.AttributeLists),
                c.Modifiers.Count > 0 ? o.Own<XP.XppclassModifiersContext>(XsRole.Modifiers) : null,
                c.Modifiers.Count > 0 ? ModifierTokens(o) : null,
                o.Token(c.Keyword),
                o.Context<XP.IdentifierContext>(c.Identifier),
                o.ContextOpt<XP.TypeparametersContext>(c.TypeParameterList),
                o.Token(c.FromKeyword),
                baseTypes,
                implements,
                constraints,
                o.Context<XP.EosContext>(c.Eos));
        }

        /// <summary>The visibility token of an XBase++ visibility section (<c>EXPORTED:</c>).</summary>
        internal static IToken XppmethodvisToken(XP.XppmethodvisContext context)
            => context.XsOrigin is { } o ? o.Token(o.Red<XS.XppVisibilitySectionSyntax>().Visibility) : context.Vis.Token;

        /// <summary>
        /// The parts of an XBase++ VAR declaration; the type, SHARED, READONLY, ASSIGNMENT with its visibility and NOSAVE are null
        /// without them, the <c>xppisin</c> is null when the declaration has none (it can be empty).
        /// </summary>
        internal static (IList<IToken> ModifierTokens, IList<XP.IdentifierContext> Vars, XP.XppisinContext Is, XP.DatatypeContext DataType,
            IToken Shared, IToken ReadOnly, IToken Assignment, IToken AssignmentVisibility, IToken Nosave) XppclassvarsParts(XP.XppclassvarsContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.Modifiers?._Tokens, context._Vars, context.Is, context.DataType, context.Shared, context.ReadOnly,
                    context.Assignment?.Start, context.Assignment?.xppvisibility().Token, context.Nosave);
            }
            var v = o.Red<XS.XppClassVarsSyntax>();
            var vars = new List<XP.IdentifierContext>();
            foreach (var id in v.Identifiers)
            {
                vars.Add(o.Context<XP.IdentifierContext>(id.Identifier));
            }
            bool hasAs = o.Token(v.AsKeyword) != null;
            bool hasIs = o.Token(v.IsKeyword) != null || o.Token(v.InKeyword) != null || (vars.Count == 1 && !hasAs);
            return (v.Modifiers.Count > 0 ? ModifierTokens(o) : null,
                vars,
                hasIs ? o.Own<XP.XppisinContext>(XsRole.IsIn) : null,
                hasAs ? o.Context<XP.DatatypeContext>(v.Type) : null,
                o.Token(v.SharedKeyword),
                o.Token(v.ReadOnlyKeyword),
                o.Token(v.AssignmentKeyword),
                o.Token(v.AssignmentVisibility),
                o.Token(v.NoSaveKeyword));
        }

        /// <summary>The attributes, the modifier tokens (null without them), the method names and the <c>xppisin</c> (null without one) of an XBase++ METHOD declaration.</summary>
        internal static (XP.AttributesContext Attributes, IList<IToken> ModifierTokens, IList<XP.IdentifierContext> Methods, XP.XppisinContext Is) XppdeclareMethodParts(XP.XppdeclareMethodContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.Attributes, context.Modifiers?._Tokens, context._Methods, context.Is);
            }
            var d = o.Red<XS.XppMethodDeclarationSyntax>();
            var methods = new List<XP.IdentifierContext>();
            foreach (var n in d.Names)
            {
                methods.Add(o.Context<XP.IdentifierContext>(n.Identifier));
            }
            bool hasIs = o.Token(d.IsKeyword) != null || o.Token(d.InKeyword) != null || methods.Count == 1;
            return (o.Attributes<XP.AttributesContext>(d.AttributeLists),
                d.Modifiers.Count > 0 ? ModifierTokens(o) : null,
                methods,
                hasIs ? o.Own<XP.XppisinContext>(XsRole.IsIn) : null);
        }

        /// <summary>The parts of an XBase++ property declaration (ACCESS/ASSIGN METHOD); the modifier tokens, VAR name and type are null without them.</summary>
        internal static (XP.AttributesContext Attributes, IList<IToken> Accessors, IList<IToken> ModifierTokens, IToken M, XP.IdentifierContext Id,
            XP.IdentifierContext VarName, XP.DatatypeContext Type, XP.EosContext End) XppdeclarepropertyParts(XP.XppdeclarepropertyContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.Attributes, context.Accessors._Tokens, context.Modifiers?._Tokens, context.M, context.Id, context.VarName, context.Type, context.end);
            }
            var p = o.Red<XS.XppPropertyDeclarationSyntax>();
            var accessors = new List<IToken>(p.Accessors.Count);
            foreach (var a in p.Accessors)
            {
                accessors.Add(o.Token(a));
            }
            return (o.Attributes<XP.AttributesContext>(p.AttributeLists),
                accessors,
                p.Modifiers.Count > 0 ? ModifierTokens(o) : null,
                o.Token(p.Keyword),
                o.Context<XP.IdentifierContext>(p.Identifier),
                o.Token(p.VarKeyword) != null ? o.Context<XP.IdentifierContext>(p.VarName) : null,
                o.Token(p.AsKeyword) != null ? o.Context<XP.DatatypeContext>(p.Type) : null,
                o.Context<XP.EosContext>(p.Eos));
        }

        /// <summary>The parts of an XBase++ METHOD implementation (<see cref="XSharpTreeTransformationCore.MemberParts"/>, with the class name before the colon), from the node or the context.</summary>
        protected static MemberParts XppmethodParts(XP.XppmethodContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return MemberParts.Of(context);
            }
            var m = o.Red<XS.XppMethodSyntax>();
            var body = o.Context<XP.StatementBlockContext>(m.Body);
            var parts = new MemberParts
            {
                Keyword = o.Token(m.Keyword),
                Attributes = o.Attributes<XP.AttributesContext>(m.AttributeLists),
                End = o.Context<XP.EosContext>(m.Eos),
                StmtBlk = body,
                StatementCount = body._Stmts.Count,
                ClassId = o.Token(m.ClassName) != null ? o.Context<XP.IdentifierContext>(m.ClassName) : null,
            };
            if (m.Modifiers.Count > 0)
            {
                parts.Modifiers = o.Own<XP.XppmemberModifiersContext>(XsRole.Modifiers);
                parts.ModifierTokens = ModifierTokens(o);
            }
            return WithSignature(parts, o);
        }

        /// <summary>The parts of an XBase++ INLINE METHOD (<see cref="XSharpTreeTransformationCore.MemberParts"/>, the keyword is INLINE), from the node or the context.</summary>
        protected static MemberParts XppinlineMethodParts(XP.XppinlineMethodContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return MemberParts.Of(context);
            }
            var m = o.Red<XS.XppInlineMethodSyntax>();
            var body = o.Context<XP.StatementBlockContext>(m.Body);
            var parts = new MemberParts
            {
                Keyword = o.Token(m.InlineKeyword),
                Attributes = o.Attributes<XP.AttributesContext>(m.AttributeLists),
                End = o.Context<XP.EosContext>(m.Eos),
                StmtBlk = body,
                StatementCount = body._Stmts.Count,
            };
            if (m.Modifiers.Count > 0)
            {
                parts.Modifiers = o.Own<XP.XppmemberModifiersContext>(XsRole.Modifiers);
                parts.ModifierTokens = ModifierTokens(o);
            }
            return WithSignature(parts, o);
        }

        /// <summary>The expression body (null without one) and the statement block of an XBase++ METHOD or INLINE METHOD.</summary>
        internal static (XP.ExpressionContext ExpressionBody, XP.StatementBlockContext Statements) XppMethodBody(XSharpParserRuleContext context)
        {
            var parts = context switch
            {
                XP.XppmethodContext m => XppmethodParts(m),
                XP.XppinlineMethodContext im => XppinlineMethodParts(im),
                _ => throw new System.InvalidOperationException("no XBase++ method: " + context.GetType().Name),
            };
            return ((XP.ExpressionContext)parts.ExpressionBody?.ContextOf(), (XP.StatementBlockContext)parts.StmtBlk?.ContextOf());
        }

        #endregion

        #region Memory variables and fields

        /// <summary>The parts of a memory variable; T is the keyword of the declaration it belongs to.</summary>
        internal static (IToken T, IToken Amp, XP.IdentifierNameContext Id, XP.ArraysubContext ArraySub, XP.ExpressionContext Expression) MemvarParts(XP.MemvarContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.T, context.Amp, context.Id.Id, context.ArraySub, context.Expression);
            }
            var d = o.Red<XS.MemvarDeclaratorSyntax>();
            return (((XSharpParserRuleContext)context.Parent).XsOrigin.FirstToken,
                o.Token(d.AmpToken),
                o.Context<XP.IdentifierNameContext>(d.Identifier, XsRole.Name),
                o.Token(d.OpenBracketToken) != null ? o.Context<XP.ArraysubContext>(d.OpenBracketToken) : null,
                o.ContextOpt<XP.ExpressionContext>(d.Initializer));
        }

        /// <summary>The keyword, the variables and the end of a MEMVAR, PARAMETERS, PRIVATE or PUBLIC statement.</summary>
        internal static (IToken T, IList<XP.MemvarContext> Vars, XP.EosContext End) MemvardeclParts(XP.MemvardeclContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.T, context._Vars, context.end);
            }
            var s = o.Red<XS.MemvarDeclarationStatementSyntax>();
            return (o.Token(s.Keyword), Memvars(o, s.Variables), o.Context<XP.EosContext>(s.Eos));
        }

        /// <summary>
        /// The parts of a file wide declaration: the keyword, the names of MEMVAR or FIELD, the variables of PUBLIC and the alias
        /// of FIELD (null without one). The FoxPro form of PUBLIC is not part of it.
        /// </summary>
        internal static (IToken Token, IList<XP.IdentifierNameContext> Names, IList<XP.MemvarContext> XVars, XP.IdentifierNameContext Alias) FilewidevarParts(XP.FilewidevarContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                // after a syntax error ANTLR can leave the keyword empty
                return (context.Token, context.Token?.Type == XP.FIELD ? context._Fields : context._Vars, context._XVars, context.Alias);
            }
            if (o.Red<Microsoft.CodeAnalysis.SyntaxNode>() is XS.FoxFileWideVariableDeclarationSyntax fox)
            {
                return (o.Token(fox.Keyword), new List<XP.IdentifierNameContext>(), new List<XP.MemvarContext>(), null);
            }
            var f = o.Red<XS.FileWideVariableDeclarationSyntax>();
            var token = o.Token(f.Keyword);
            var names = new List<XP.IdentifierNameContext>();
            if (token.Type == XP.PUBLIC)
            {
                return (token, names, Memvars(o, f.Variables), null);
            }
            foreach (var v in f.Variables)
            {
                names.Add(o.Context<XP.IdentifierNameContext>(v.Identifier, XsRole.Name));
            }
            return (token, names, new List<XP.MemvarContext>(), o.Token(f.InKeyword) != null ? o.Context<XP.IdentifierNameContext>(f.Alias, XsRole.Name) : null);
        }

        /// <summary>The fields and the alias (null without one) of a FIELD statement.</summary>
        internal static (IList<XP.IdentifierNameContext> Fields, XP.IdentifierNameContext Alias) FielddeclParts(XP.FielddeclContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context._Fields, context.Alias);
            }
            var s = o.Red<XS.FieldStatementSyntax>();
            var fields = new List<XP.IdentifierNameContext>();
            foreach (var field in s.Fields)
            {
                fields.Add(o.Context<XP.IdentifierNameContext>(field.Identifier, XsRole.Name));
            }
            return (fields, s.Alias != null ? o.Context<XP.IdentifierNameContext>(s.Alias.Identifier, XsRole.Name) : null);
        }

        private static XP.MemvardeclContext MemvardeclPart(XP.MemvardeclStmtContext context)
            => context.XsOrigin != null ? context.XsOrigin.Own<XP.MemvardeclContext>(XsRole.Declaration) : context.Decl;

        private static List<XP.MemvarContext> Memvars(XsOrigin o, Microsoft.CodeAnalysis.SeparatedSyntaxList<XS.MemvarDeclaratorSyntax> variables)
        {
            var vars = new List<XP.MemvarContext>();
            foreach (var v in variables)
            {
                vars.Add(o.Context<XP.MemvarContext>(v));
            }
            return vars;
        }

        #endregion
    }
}
