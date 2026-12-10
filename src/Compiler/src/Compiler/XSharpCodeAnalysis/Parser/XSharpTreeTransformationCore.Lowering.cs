//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable

using System;
using System.Collections.Generic;
using Antlr4.Runtime;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XP = LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;
using XS = XSharp.Syntax;
using XsOrigin = XSharp.Syntax.Bridge.XsOrigin;
using XsRole = XSharp.Syntax.Bridge.XsRole;
using RedToken = Microsoft.CodeAnalysis.SyntaxToken;

namespace Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// The construct families lowered from the new parser's tree (<c>/parser:xs</c>): the method of a family reads tokens, optional
    /// parts and the form from the X# node of the context (<see cref="XSharpParserRuleContext.XsOrigin"/>) instead of the context's
    /// fields; the C# construction is the one of the context-based method, line for line. The children's lowered results are still
    /// on their contexts, reached through the node occurrence (<see cref="XsOrigin"/>); the result is put on the family's own
    /// context, so that parents not moved yet read it as before.
    /// </summary>
    internal partial class XSharpTreeTransformationCore
    {
        #region Control statements

        private void LowerWhile(XP.WhileStmtContext context, XsOrigin o)
        {
            var w = o.Red<XS.DoWhileStatementSyntax>();
            var expr = o.Context<XP.ExpressionContext>(w.Condition);
            context.SetSequencePoint(expr);
            var whileKwd = o.Token(w.WhileKeyword).SyntaxKeyword();

            StatementSyntax whileStmt = _syntaxFactory.WhileStatement(
                attributeLists: default,
                whileKeyword: whileKwd,
                SyntaxFactory.OpenParenToken,
                expr.Get<ExpressionSyntax>(),
                SyntaxFactory.CloseParenToken,
                o.Context<XP.StatementBlockContext>(w.Statements).Get<BlockSyntax>());
            context.Put(whileStmt);
        }

        private void LowerRepeat(XP.RepeatStmtContext context, XsOrigin o)
        {
            var rp = o.Red<XS.RepeatStatementSyntax>();
            var expr = o.Context<XP.ExpressionContext>(rp.Condition);
            context.SetSequencePoint(o.Context<XP.EosContext>(rp.Eos));
            expr.SetSequencePoint();
            var doKwd = o.Token(rp.RepeatKeyword).SyntaxKeyword();
            var doStmt = _syntaxFactory.DoStatement(
                attributeLists: default,
                doKwd,
                o.Context<XP.StatementBlockContext>(rp.Block).Get<BlockSyntax>(),
                SyntaxFactory.MakeToken(SyntaxKind.WhileKeyword),
                SyntaxFactory.OpenParenToken,
                _syntaxFactory.PrefixUnaryExpression(SyntaxKind.LogicalNotExpression, SyntaxFactory.MakeToken(SyntaxKind.ExclamationToken),
                    expr.Get<ExpressionSyntax>()),
                SyntaxFactory.CloseParenToken,
                SyntaxFactory.SemicolonToken);
            context.Put(doStmt);
        }

        private void LowerFor(XP.ForStmtContext context, XsOrigin o)
        {
            var f = o.Red<XS.ForStatementSyntax>();
            ExpressionSyntax assignExpr, whileExpr, incrExpr, iterExpr, initExpr;
            context.SetSequencePoint(o.Context<XP.EosContext>(f.Eos));
            var dir = o.Token(f.ToKeyword);
            bool declaration = f.LocalKeyword.Node != null || f.VarKeyword.Node != null;
            XP.IdentifierContext forIter = null;
            if (!declaration)
            {
                // the plain form: ANTLR's FOR has one expression for i := 1 (or the comparison i = 1), the new tree the variable
                // and the initial value apart; the bridge builds that expression's context, the old lowering handles it
                var assignContext = o.Own<XP.ExpressionContext>(XsRole.ForAssignment);
                var left = o.Context<XP.ExpressionContext>(f.Variable);
                var right = o.Context<XP.ExpressionContext>(f.InitialValue);
                var assign = assignContext as XP.AssignmentExpressionContext;
                var bin = assignContext as XP.BinaryExpressionContext;
                if (assign == null && bin == null)
                {
                    context.Put(GenerateEmptyStatement());
                    ParseErrors.Add(new ParseErrorData(dir, ErrorCode.ERR_SyntaxError, ":="));
                    return;
                }
                if (assign != null)
                {
                    assignContext.SetSequencePoint();
                    iterExpr = left.Get<ExpressionSyntax>();
                    initExpr = right.Get<ExpressionSyntax>();
                    assignExpr = assign.Get<ExpressionSyntax>();
                    iterExpr.XNode = left;
                    initExpr.XNode = right;
                }
                else // must be a binary expression then
                {
                    if (o.Token(f.AssignToken).Type != XP.EQ)
                    {
                        context.Put(GenerateEmptyStatement());
                        ParseErrors.Add(new ParseErrorData(dir, ErrorCode.ERR_SyntaxError, ":="));
                        return;
                    }
                    assignContext.SetSequencePoint();
                    iterExpr = left.Get<ExpressionSyntax>();
                    initExpr = right.Get<ExpressionSyntax>();
                    assignExpr = MakeSimpleAssignment(iterExpr, initExpr);
                    assignExpr.XGenerated = true;
                    iterExpr.XNode = left;
                    initExpr.XNode = right;
                }
            }
            else
            {
                forIter = o.Context<XP.IdentifierContext>(((XS.NameExpressionSyntax)f.Variable).Identifier);
                var expr = o.Context<XP.ExpressionContext>(f.InitialValue);
                iterExpr = _syntaxFactory.IdentifierName(forIter.Get<SyntaxToken>());
                iterExpr.XNode = forIter;
                initExpr = expr.Get<ExpressionSyntax>();
                assignExpr = MakeSimpleAssignment(iterExpr, initExpr);
                assignExpr.XNode = expr;
                assignExpr.XGenerated = true;
                initExpr.XNode = expr;
                expr.SetSequencePoint();
                forIter.SetSequencePoint();
            }
            var finalExpr = o.Context<XP.ExpressionContext>(f.FinalValue);
            XP.ExpressionContext step;
            if (f.StepValue == null)
            {
                step = FixPosition(new XP.PrimaryExpressionContext(FixPosition(new XP.ExpressionContext(), context.Stop)), context.Stop);
                step.Put(GenerateLiteral("1", 1));
                context.Step = step;
            }
            else
            {
                step = o.Context<XP.ExpressionContext>(f.StepValue);
                step.SetSequencePoint();
            }
            switch (dir.Type)
            {
                case XP.DOWNTO:
                    whileExpr = _syntaxFactory.BinaryExpression(SyntaxKind.GreaterThanOrEqualExpression,
                        iterExpr,
                        SyntaxFactory.MakeToken(SyntaxKind.GreaterThanEqualsToken),
                        finalExpr.Get<ExpressionSyntax>());
                    incrExpr = _syntaxFactory.AssignmentExpression(SyntaxKind.SubtractAssignmentExpression,
                        iterExpr,
                        SyntaxFactory.MakeToken(SyntaxKind.MinusEqualsToken),
                        step.Get<ExpressionSyntax>());
                    incrExpr.XGenerated = true;
                    whileExpr.XNode = finalExpr;
                    incrExpr.XNode = step;
                    finalExpr.SetSequencePoint();
                    step.SetSequencePoint();
                    break;
                case XP.UPTO:
                    whileExpr = _syntaxFactory.BinaryExpression(SyntaxKind.LessThanOrEqualExpression,
                            iterExpr,
                            SyntaxFactory.MakeToken(SyntaxKind.LessThanEqualsToken),
                            finalExpr.Get<ExpressionSyntax>());

                    incrExpr = _syntaxFactory.AssignmentExpression(SyntaxKind.AddAssignmentExpression,
                                iterExpr,
                                SyntaxFactory.MakeToken(SyntaxKind.PlusEqualsToken),
                                step.Get<ExpressionSyntax>());
                    whileExpr.XNode = finalExpr;
                    incrExpr.XNode = step;
                    incrExpr.XGenerated = true;
                    finalExpr.SetSequencePoint();
                    step.SetSequencePoint();
                    break;
                case XP.TO:
                default:
                    //
                    var compExpr = _syntaxFactory.BinaryExpression(SyntaxKind.GreaterThanExpression,
                        step.Get<ExpressionSyntax>(),
                        SyntaxFactory.MakeToken(SyntaxKind.GreaterThanToken),
                        GenerateLiteral(0));
                    var ltExpr = _syntaxFactory.BinaryExpression(SyntaxKind.LessThanOrEqualExpression,
                            iterExpr,
                            SyntaxFactory.MakeToken(SyntaxKind.LessThanEqualsToken),
                            finalExpr.Get<ExpressionSyntax>());
                    var gtExpr = _syntaxFactory.BinaryExpression(SyntaxKind.GreaterThanOrEqualExpression,
                            iterExpr,
                            SyntaxFactory.MakeToken(SyntaxKind.GreaterThanEqualsToken),
                            finalExpr.Get<ExpressionSyntax>());
                    whileExpr = MakeConditional(compExpr, ltExpr, gtExpr);
                    whileExpr.XGenerated = true;
                    incrExpr = _syntaxFactory.AssignmentExpression(SyntaxKind.AddAssignmentExpression,
                                iterExpr,
                                SyntaxFactory.MakeToken(SyntaxKind.PlusEqualsToken),
                                step.Get<ExpressionSyntax>());
                    incrExpr.XGenerated = true;
                    whileExpr.XNode = finalExpr;
                    incrExpr.XNode = step;
                    incrExpr.XGenerated = true;
                    finalExpr.SetSequencePoint();
                    step.SetSequencePoint();
                    break;
            }
            VariableDeclarationSyntax decl = null;
            var init = _pool.AllocateSeparated<ExpressionSyntax>();
            if (declaration)
            {
                decl = _syntaxFactory.VariableDeclaration(
                    o.ContextOpt<XP.DatatypeContext>(f.Type)?.Get<TypeSyntax>() ?? _impliedType,
                    MakeSeparatedList(GenerateVariable(
                        forIter.Get<SyntaxToken>(), initExpr)));
                decl.XNode = forIter;
                forIter.SetSequencePoint();
            }
            else
            {
                init.Add(assignExpr);
            }
            var incr = _pool.AllocateSeparated<ExpressionSyntax>();
            incr.Add(incrExpr);
            var forKwd = o.Token(f.ForKeyword).SyntaxKeyword();
            StatementSyntax forStmt = _syntaxFactory.ForStatement(
                attributeLists: default,
                forKwd,
                SyntaxFactory.OpenParenToken,
                decl,
                init,
                SyntaxFactory.SemicolonToken,
                whileExpr,
                SyntaxFactory.SemicolonToken,
                incr,
                SyntaxFactory.CloseParenToken,
                o.Context<XP.StatementBlockContext>(f.Statements).Get<BlockSyntax>());
            _pool.Free(init);
            _pool.Free(incr);
            context.Put(forStmt);
        }

        private void LowerForeach(XP.ForeachStmtContext context, XsOrigin o)
        {
            var fe = o.Red<XS.ForeachStatementSyntax>();
            var idContext = o.Context<XP.VaridentifierContext>(fe.Identifier, fe.MKeyword.Node != null ? fe.MKeyword : fe.Identifier);
            var container = o.Context<XP.ExpressionContext>(fe.Container);
            context.SetSequencePoint(o.Context<XP.EosContext>(fe.Eos));
            idContext.SetSequencePoint();
            container.SetSequencePoint();
            var f = o.Token(fe.ForeachKeyword.Node != null ? fe.ForeachKeyword : fe.ForKeyword);
            if (f is XSharpToken t && t.Type == XSharpLexer.FOR)
            {
                t.Type = XSharpLexer.FOREACH;
            }
            var foreachKwd = f.SyntaxKeyword();
            var dt = _impliedType;
            bool declareslocal = true;
            if (fe.Type != null)
            {
                dt = o.Context<XP.DatatypeContext>(fe.Type).Get<TypeSyntax>();
            }
            else if (fe.VarKeyword.Node == null)
            {
                declareslocal = false;
                dt = DefaultType();
            }
            var block = o.Context<XP.StatementBlockContext>(fe.Statements).Get<BlockSyntax>();
            var id = idContext.Get<SyntaxToken>();
            if (!declareslocal)
            {
                // if there is not a new local for the block then we generate a temp local for the iterator
                // and assign that iterator to the local that was declared outside of the loop
                var lhs = GenerateSimpleName(id.GetValueText());
                var name = XSharpSpecialNames.LocalPrefix + f.StartIndex.ToString();
                id = SyntaxFactory.MakeIdentifier(name);
                var rhs = GenerateSimpleName(name);
                var stmt = GenerateExpressionStatement(MakeSimpleAssignment(lhs, rhs), context, true);
                var list = new List<StatementSyntax>() { stmt };
                list.Add(block);
                block = MakeBlock(list);
            }
            StatementSyntax forStmt = _syntaxFactory.ForEachStatement(
                attributeLists: default,
                awaitKeyword: o.Token(fe.AwaitKeyword)?.SyntaxKeyword(),
                foreachKwd,
                SyntaxFactory.OpenParenToken,
                dt,
                id,
                SyntaxFactory.MakeToken(SyntaxKind.InKeyword),
                container.Get<ExpressionSyntax>(),
                SyntaxFactory.CloseParenToken,
                block);
            context.Put(forStmt);
        }

        private void LowerIf(XP.IfStmtContext context, XsOrigin o)
        {
            var ifs = o.Red<XS.IfStatementSyntax>();
            var parts = new List<CondPart>(1 + ifs.ElseIfClauses.Count)
            {
                MakeCondPart(o, o.Own<XP.CondBlockContext>(XsRole.FirstCondBlock), ifs.IfKeyword, ifs.Condition, ifs.Eos, ifs.Statements)
            };
            foreach (var ei in ifs.ElseIfClauses)
            {
                parts.Add(MakeCondPart(o, o.Context<XP.CondBlockContext>(ei), ei.ElseIfKeyword, ei.Condition, ei.Eos, ei.Statements));
            }
            XP.StatementBlockContext elseBlock = null;
            if (ifs.ElseClause != null)
            {
                elseBlock = o.Context<XP.StatementBlockContext>(ifs.ElseClause.Statements);
                elseBlock.Start = o.Token(ifs.ElseClause.ElseKeyword);
            }
            ExitConditionalStatement(context, parts, elseBlock);
        }

        private void LowerCase(XP.CaseStmtContext context, XsOrigin o)
        {
            var dc = o.Red<XS.DoCaseStatementSyntax>();
            var parts = new List<CondPart>(dc.CaseClauses.Count);
            foreach (var c in dc.CaseClauses)
            {
                parts.Add(MakeCondPart(o, o.Context<XP.CondBlockContext>(c), c.CaseKeyword, c.Condition, c.Eos, c.Statements));
            }
            XP.StatementBlockContext otherwiseBlock = null;
            if (dc.OtherwiseClause != null)
            {
                otherwiseBlock = o.Context<XP.StatementBlockContext>(dc.OtherwiseClause.Statements);
                otherwiseBlock.Start = o.Token(dc.OtherwiseClause.OtherwiseKeyword);
            }
            ExitConditionalStatement(context, parts, otherwiseBlock);
        }

        private static CondPart MakeCondPart(XsOrigin o, XP.CondBlockContext block, RedToken keyword, XS.ExpressionSyntax condition, RedToken eos,
            XS.StatementBlockSyntax statements)
            => new CondPart(block, o.Context<XP.ExpressionContext>(condition), o.Context<XP.StatementBlockContext>(statements),
                o.Token(keyword), o.Token(eos));

        /// <summary>
        /// An IF, ELSEIF or CASE block: its node is the ELSEIF or CASE clause, for the first IF block the IF statement (the first block
        /// has no node of its own).
        /// </summary>
        private void LowerCondBlock(XP.CondBlockContext context, XsOrigin o)
        {
            CondBlockTokens(o, out var keyword, out var eos);
            var st = o.Token(keyword);
            context.SetSequencePoint(st, o.Token(eos));
            context.Start = st;
        }

        /// <summary>The keyword and the end of statement of an IF, ELSEIF or CASE block's node.</summary>
        internal static void CondBlockTokens(XsOrigin o, out RedToken keyword, out RedToken eos)
        {
            switch (o.Red<XS.XsSyntaxNode>())
            {
                case XS.IfStatementSyntax i:
                    keyword = i.IfKeyword;
                    eos = i.Eos;
                    break;
                case XS.ElseIfClauseSyntax e:
                    keyword = e.ElseIfKeyword;
                    eos = e.Eos;
                    break;
                default:
                    var c = (XS.CaseClauseSyntax)o.Red<XS.XsSyntaxNode>();
                    keyword = c.CaseKeyword;
                    eos = c.Eos;
                    break;
            }
        }

        #endregion

        #region Simple statements

        private void LowerExpressionStmt(XP.ExpressionStmtContext context, XsOrigin o)
        {
            var es = o.Red<XS.ExpressionStatementSyntax>();
            var exprs = new List<XP.ExpressionContext>(es.Expressions.Count);
            foreach (var e in es.Expressions)
            {
                exprs.Add(o.Context<XP.ExpressionContext>(e));
            }
            context.SetSequencePoint(exprs[0].Start, exprs[0].Stop);
            var stmt = HandleExpressionStmt(exprs);
            context.Put(stmt);
        }

        /// <summary>
        /// The returned expression's context of a RETURN statement; null for <c>RETURN</c> and <c>RETURN VOID</c>. VOID is an
        /// expression node in the new tree and a token of the statement in ANTLR's (<c>Void=VOID</c>).
        /// </summary>
        protected static XP.ExpressionContext ReturnExpression(XsOrigin o, XS.ReturnStatementSyntax r, out bool isVoid)
        {
            isVoid = r.Expression switch
            {
                XS.PredefinedTypeSyntax v => o.Token(v.Keyword).Type == XSharpLexer.VOID,
                XS.NameExpressionSyntax vn => o.Token(vn.Identifier).Type == XSharpLexer.VOID,
                _ => false
            };
            return isVoid ? null : o.ContextOpt<XP.ExpressionContext>(r.Expression);
        }

        protected virtual void LowerReturn(XP.ReturnStmtContext context, XsOrigin o)
        {
            var r = o.Red<XS.ReturnStatementSyntax>();
            context.SetSequencePoint(o.Context<XP.EosContext>(r.Eos));
            var expr = ReturnExpression(o, r, out var isVoid)?.Get<ExpressionSyntax>();
            var ent = CurrentMember;
            if (isVoid && ent != null && !ent.Data.MustBeVoid)
            {
                expr = GenerateLiteral(0);
            }
            // / vo9 is handled in the Subclass
            context.Put(GenerateReturn(expr, false, o.Token(r.ReturnKeyword)));
        }

        private void LowerYield(XP.YieldStmtContext context, XsOrigin o)
        {
            var y = o.Red<XS.YieldStatementSyntax>();
            SyntaxKind kind;
            ExpressionSyntax arg;
            SyntaxToken token;
            context.SetSequencePoint(o.Context<XP.EosContext>(y.Eos));
            if (CurrentMember != null)
                CurrentMember.Data.HasYield = true;
            if (o.Token(y.ReturnKeyword) == null)  // yield exit or yield break
            {
                kind = SyntaxKind.YieldBreakStatement;
                arg = null;
                token = o.Token(y.BreakKeyword).SyntaxKeyword();
            }
            else                   // yield return
            {
                kind = SyntaxKind.YieldReturnStatement;
                arg = o.ContextOpt<XP.ExpressionContext>(y.Expression)?.Get<ExpressionSyntax>();
                token = o.Token(y.ReturnKeyword).SyntaxKeyword();
            }
            context.Put(_syntaxFactory.YieldStatement(kind, attributeLists: default,
                                    o.Token(y.YieldKeyword).SyntaxKeyword(), token, arg,
                SyntaxFactory.SemicolonToken));
        }

        /// <summary>The expressions' contexts of a <c>?</c> or <c>??</c> statement.</summary>
        protected static List<XP.ExpressionContext> QoutExpressions(XsOrigin o, XS.QoutStatementSyntax q)
        {
            var exprs = new List<XP.ExpressionContext>(q.Expressions.Count);
            foreach (var e in q.Expressions)
            {
                exprs.Add(o.Context<XP.ExpressionContext>(e));
            }
            return exprs;
        }

        protected virtual void LowerQout(XP.QoutStmtContext context, XsOrigin o)
        {
            var q = o.Red<XS.QoutStatementSyntax>();
            var qTok = o.Token(q.QuestionToken);
            var exprs = QoutExpressions(o, q);
            ArgumentSyntax arg;
            ExpressionSyntax expr;
            // If Runtime included
            // Simply generate call to Functions.QOut or QQOut
            // This is done in VOTreeTransForm
            context.SetSequencePoint(o.Context<XP.EosContext>(q.Eos));
            if (!(exprs.Count > 0))
            {
                if (qTok.Type == XP.QMARK)
                {
                    expr = GenerateMethodCall(SystemQualifiedNames.WriteLine);
                    context.Put(GenerateExpressionStatement(expr, context));
                }
                else
                {
                    context.Put(GenerateEmptyStatement());
                }
            }
            else
            {
                // build list of arguments and a matching string.Format mask
                // when single question mark, then start with newline
                string mask = qTok.Type == XP.QMARK ? "\r\n" : String.Empty;
                var args = new List<ArgumentSyntax>();
                foreach (var eCtx in exprs)
                {
                    if (args.Count > 0)
                    {
                        mask += " ";
                    }
                    mask += "{" + args.Count.ToString() + "}";
                    expr = eCtx.Get<ExpressionSyntax>();
                    arg = MakeArgument(expr);
                    args.Add(arg);
                }
                args.Insert(0, MakeArgument(GenerateLiteral(mask)));
                // convert args to Array because the overload that receives a collection expects another kind of object
                var arglist = _syntaxFactory.ArgumentList(
                                SyntaxFactory.OpenParenToken,
                                MakeSeparatedList<ArgumentSyntax>(args.ToArray()),
                                SyntaxFactory.CloseParenToken);

                expr = GenerateMethodCall(SystemQualifiedNames.Write, arglist);
                context.Put(GenerateExpressionStatement(expr, context));
            }
        }

        /// <summary>
        /// The keyword, the expression (null when absent) and the end of statement of an EXIT, LOOP, BREAK or THROW statement:
        /// one rule in ANTLR (<c>jumpStmt</c>), a jump and a throw statement in the new tree.
        /// </summary>
        internal static void JumpParts(XsOrigin o, out RedToken keyword, out XS.ExpressionSyntax expression, out RedToken eos)
        {
            switch (o.Red<XS.XsSyntaxNode>())
            {
                case XS.JumpStatementSyntax j:
                    keyword = j.Keyword;
                    expression = j.Expression;
                    eos = j.Eos;
                    break;
                default:
                    var t = (XS.ThrowStatementSyntax)o.Red<XS.XsSyntaxNode>();
                    keyword = t.ThrowKeyword;
                    expression = t.Expression;
                    eos = t.Eos;
                    break;
            }
        }

        protected virtual void LowerJump(XP.JumpStmtContext context, XsOrigin o)
        {
            JumpParts(o, out var keyword, out var expression, out var eos);
            var key = o.Token(keyword);
            context.SetSequencePoint(o.Context<XP.EosContext>(eos));
            switch (key.Type)
            {
                case XP.EXIT:
                    context.Put(_syntaxFactory.BreakStatement(attributeLists: default, key.SyntaxKeyword(),
                        SyntaxFactory.SemicolonToken));
                    break;
                case XP.LOOP:
                    context.Put(_syntaxFactory.ContinueStatement(attributeLists: default, key.SyntaxKeyword(),
                        SyntaxFactory.SemicolonToken));
                    break;
                case XP.BREAK:
                    // Error already handled in ParseErrorAnalysis
                    break;
                case XP.THROW:
                    context.Put(_syntaxFactory.ThrowStatement(attributeLists: default, key.SyntaxKeyword(),
                        o.ContextOpt<XP.ExpressionContext>(expression).Get<ExpressionSyntax>(),
                        SyntaxFactory.SemicolonToken));
                    break;

            }
        }

        private void LowerNop(XP.NopStmtContext context, XsOrigin o)
        {
            context.SetSequencePoint(o.Context<XP.EosContext>(o.Red<XS.NopStatementSyntax>().Eos));
            context.Put(GenerateEmptyStatement());
        }

        private void LowerDo(XP.DoStmtContext context, XsOrigin o)
        {
            var d = o.Red<XS.DoStatementSyntax>();
            var id = o.Context<XP.VaridentifierNameContext>(d.Identifier, d.MKeyword.Node != null ? d.MKeyword : d.Identifier);
            var argListContext = o.Token(d.WithKeyword) != null ? o.Own<XP.ArgumentListContext>(XsRole.DoArguments) : null;
            var name = id.Id.GetText();
            var isAmp = o.Token(d.AmpToken) != null;
            ArgumentListSyntax argList = GetArguments(argListContext);
            // DO .. WITH ...,... passes arguments by reference
            if (argList.Arguments.Count > 0 || isAmp)
            {
                var newargs = new List<ArgumentSyntax>();
                for (int iArg = 0; iArg < argList.Arguments.Count; iArg++)
                {
                    var arg = argList.Arguments[iArg];
                    var exp = arg.Expression;
                    if (exp is IdentifierNameSyntax)
                    {
                        arg = MakeArgument(exp, true);
                        context.HasRefArguments = true;
                    }
                    newargs.Add(arg);
                }
                if (isAmp)
                {
                    var funcName = MakeArgument(id.Get<ExpressionSyntax>());
                    newargs.Insert(0, funcName);
                    name = ReservedNames.CallClipFunc;
                }
                argList = MakeArgumentList(newargs.ToArray());
                if (argListContext != null)
                {
                    argListContext.Put(argList);
                }
            }

            var expr = GenerateMethodCall(name, argList);
            context.Put(GenerateExpressionStatement(expr, context));
        }

        #endregion
    }
}
