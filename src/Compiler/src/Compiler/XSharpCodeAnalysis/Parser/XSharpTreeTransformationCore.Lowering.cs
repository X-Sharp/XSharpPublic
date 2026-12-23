//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable

using System;
using System.Collections.Generic;
using System.Linq;
using Antlr4.Runtime;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XP = LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;
using XS = XSharp.Syntax;
using XsNode = XSharp.Syntax.Bridge.XsNode;
using XsOrigin = XSharp.Syntax.Bridge.XsOrigin;
using XsRole = XSharp.Syntax.Bridge.XsRole;
using XsSignature = XSharp.Syntax.Bridge.XsSignature;
using XsSyntaxKind = XSharp.Syntax.XsSyntaxKind;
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

        private void LowerWhile(XsNode n)
        {
            var o = n.Origin;
            var w = o.Red<XS.DoWhileStatementSyntax>();
            var expr = o.Node(w.Condition);
            n.SetSequencePoint(expr);
            var whileKwd = o.Token(w.WhileKeyword).SyntaxKeyword();

            StatementSyntax whileStmt = _syntaxFactory.WhileStatement(
                attributeLists: default,
                whileKeyword: whileKwd,
                SyntaxFactory.OpenParenToken,
                expr.Get<ExpressionSyntax>(),
                SyntaxFactory.CloseParenToken,
                o.Node(w.Statements).Get<BlockSyntax>());
            n.Put(whileStmt);
        }

        private void LowerRepeat(XsNode n)
        {
            var o = n.Origin;
            var rp = o.Red<XS.RepeatStatementSyntax>();
            var expr = o.Node(rp.Condition);
            n.SetSequencePoint(o.Node(rp.Eos));
            expr.SetSequencePoint();
            var doKwd = o.Token(rp.RepeatKeyword).SyntaxKeyword();
            var doStmt = _syntaxFactory.DoStatement(
                attributeLists: default,
                doKwd,
                o.Node(rp.Block).Get<BlockSyntax>(),
                SyntaxFactory.MakeToken(SyntaxKind.WhileKeyword),
                SyntaxFactory.OpenParenToken,
                _syntaxFactory.PrefixUnaryExpression(SyntaxKind.LogicalNotExpression, SyntaxFactory.MakeToken(SyntaxKind.ExclamationToken),
                    expr.Get<ExpressionSyntax>()),
                SyntaxFactory.CloseParenToken,
                SyntaxFactory.SemicolonToken);
            n.Put(doStmt);
        }

        /// <summary>
        /// Is the expression of FOR without LOCAL or VAR (role <see cref="XsRole.ForAssignment"/>) a comparison: the bridge builds it
        /// as ANTLR reads it, a binary expression for <c>FOR i = 1</c> ('=' is no assignment operator of the expression rule), an
        /// assignment otherwise.
        /// </summary>
        internal static bool ForAssignmentIsComparison(XsOrigin o)
            => o.Token(o.Red<XS.ForStatementSyntax>().AssignToken).Type == XP.EQ;

        private void LowerFor(XsNode n)
        {
            var o = n.Origin;
            var f = o.Red<XS.ForStatementSyntax>();
            ExpressionSyntax assignExpr, whileExpr, incrExpr, iterExpr, initExpr;
            n.SetSequencePoint(o.Node(f.Eos));
            var dir = o.Token(f.ToKeyword);
            bool declaration = f.LocalKeyword.Node != null || f.VarKeyword.Node != null;
            XsNode forIter = null;
            if (!declaration)
            {
                // the plain form: ANTLR's FOR has one expression for i := 1 (or the comparison i = 1), the new tree the variable
                // and the initial value apart; the bridge builds that expression's context, the old lowering handles it
                var assignNode = o.OwnNode(XsRole.ForAssignment);
                var left = o.Node(f.Variable);
                var right = o.Node(f.InitialValue);
                if (!ForAssignmentIsComparison(o))
                {
                    assignNode.SetSequencePoint();
                    iterExpr = left.Get<ExpressionSyntax>();
                    initExpr = right.Get<ExpressionSyntax>();
                    assignExpr = assignNode.Get<ExpressionSyntax>();
                    iterExpr.XNode = left.LinkTarget();
                    initExpr.XNode = right.LinkTarget();
                }
                else // must be a binary expression then
                {
                    assignNode.SetSequencePoint();
                    iterExpr = left.Get<ExpressionSyntax>();
                    initExpr = right.Get<ExpressionSyntax>();
                    assignExpr = MakeSimpleAssignment(iterExpr, initExpr);
                    assignExpr.XGenerated = true;
                    iterExpr.XNode = left.LinkTarget();
                    initExpr.XNode = right.LinkTarget();
                }
            }
            else
            {
                forIter = o.Node(((XS.NameExpressionSyntax)f.Variable).Identifier);
                var expr = o.Node(f.InitialValue);
                iterExpr = _syntaxFactory.IdentifierName(forIter.Get<SyntaxToken>());
                iterExpr.XNode = forIter.LinkTarget();
                initExpr = expr.Get<ExpressionSyntax>();
                assignExpr = MakeSimpleAssignment(iterExpr, initExpr);
                assignExpr.XNode = expr.LinkTarget();
                assignExpr.XGenerated = true;
                initExpr.XNode = expr.LinkTarget();
                expr.SetSequencePoint();
                forIter.SetSequencePoint();
            }
            var finalExpr = o.Node(f.FinalValue);
            IXLowerNode step;
            if (f.StepValue == null)
            {
                // STEP 1: a generated expression at the end of the statement (the ANTLR path also stores it in the context's Step,
                // which nothing reads after the transformation)
                var stop = n.Stop;
                step = FixPosition(new XP.PrimaryExpressionContext(FixPosition(new XP.ExpressionContext(), stop)), stop);
                step.Put(GenerateLiteral("1", 1));
            }
            else
            {
                step = o.Node(f.StepValue);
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
                    whileExpr.XNode = finalExpr.LinkTarget();
                    incrExpr.XNode = step.LinkTarget();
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
                    whileExpr.XNode = finalExpr.LinkTarget();
                    incrExpr.XNode = step.LinkTarget();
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
                    whileExpr.XNode = finalExpr.LinkTarget();
                    incrExpr.XNode = step.LinkTarget();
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
                    o.NodeOpt(f.Type)?.Get<TypeSyntax>() ?? _impliedType,
                    MakeSeparatedList(GenerateVariable(
                        forIter.Get<SyntaxToken>(), initExpr)));
                decl.XNode = forIter.LinkTarget();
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
                o.Node(f.Statements).Get<BlockSyntax>());
            _pool.Free(init);
            _pool.Free(incr);
            n.Put(forStmt);
        }

        private void LowerForeach(XsNode n)
        {
            var o = n.Origin;
            var fe = o.Red<XS.ForeachStatementSyntax>();
            var idContext = o.Node(fe.Identifier, fe.MKeyword.Node != null ? fe.MKeyword : fe.Identifier);
            var container = o.Node(fe.Container);
            n.SetSequencePoint(o.Node(fe.Eos));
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
                dt = o.Node(fe.Type).Get<TypeSyntax>();
            }
            else if (fe.VarKeyword.Node == null)
            {
                declareslocal = false;
                dt = DefaultType();
            }
            var block = o.Node(fe.Statements).Get<BlockSyntax>();
            var id = idContext.Get<SyntaxToken>();
            if (!declareslocal)
            {
                // if there is not a new local for the block then we generate a temp local for the iterator
                // and assign that iterator to the local that was declared outside of the loop
                var lhs = GenerateSimpleName(id.GetValueText());
                var name = XSharpSpecialNames.LocalPrefix + f.StartIndex.ToString();
                id = SyntaxFactory.MakeIdentifier(name);
                var rhs = GenerateSimpleName(name);
                var stmt = GenerateExpressionStatement(MakeSimpleAssignment(lhs, rhs), n, true);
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
            n.Put(forStmt);
        }

        private void LowerIf(XsNode n)
        {
            var o = n.Origin;
            var ifs = o.Red<XS.IfStatementSyntax>();
            var parts = new List<CondPart>(1 + ifs.ElseIfClauses.Count)
            {
                MakeCondPart(o, o.OwnNode(XsRole.FirstCondBlock), ifs.IfKeyword, ifs.Condition, ifs.Eos, ifs.Statements)
            };
            foreach (var ei in ifs.ElseIfClauses)
            {
                parts.Add(MakeCondPart(o, o.Node(ei), ei.ElseIfKeyword, ei.Condition, ei.Eos, ei.Statements));
            }
            XsNode elseBlock = null;
            if (ifs.ElseClause != null)
            {
                elseBlock = o.Node(ifs.ElseClause.Statements);
                elseBlock.Start = o.Token(ifs.ElseClause.ElseKeyword);
            }
            ExitConditionalStatement(n, parts, elseBlock);
        }

        private void LowerCase(XsNode n)
        {
            var o = n.Origin;
            var dc = o.Red<XS.DoCaseStatementSyntax>();
            var parts = new List<CondPart>(dc.CaseClauses.Count);
            foreach (var c in dc.CaseClauses)
            {
                parts.Add(MakeCondPart(o, o.Node(c), c.CaseKeyword, c.Condition, c.Eos, c.Statements));
            }
            XsNode otherwiseBlock = null;
            if (dc.OtherwiseClause != null)
            {
                otherwiseBlock = o.Node(dc.OtherwiseClause.Statements);
                otherwiseBlock.Start = o.Token(dc.OtherwiseClause.OtherwiseKeyword);
            }
            ExitConditionalStatement(n, parts, otherwiseBlock);
        }

        private static CondPart MakeCondPart(XsOrigin o, XsNode block, RedToken keyword, XS.ExpressionSyntax condition, RedToken eos,
            XS.StatementBlockSyntax statements)
            => new CondPart(block, o.Node(condition), o.Node(statements), o.Token(keyword), o.Token(eos));

        /// <summary>
        /// An IF, ELSEIF or CASE block: its node is the ELSEIF or CASE clause, for the first IF block the IF statement (the first block
        /// has no node of its own).
        /// </summary>
        private void LowerCondBlock(XsNode n)
        {
            CondBlockTokens(n.Origin, out var keyword, out var eos);
            var st = n.Origin.Token(keyword);
            n.SetSequencePoint(st, n.Origin.Token(eos));
            n.Start = st;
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

        private void LowerExpressionStmt(XsNode n)
        {
            var o = n.Origin;
            var es = o.Red<XS.ExpressionStatementSyntax>();
            var exprs = new List<XsNode>(es.Expressions.Count);
            foreach (var e in es.Expressions)
            {
                exprs.Add(o.Node(e));
            }
            n.SetSequencePoint(exprs[0].Start, exprs[0].Stop);
            var stmt = HandleExpressionStmt(exprs);
            n.Put(stmt);
        }

        /// <summary>
        /// The returned expression's side object of a RETURN statement; null for <c>RETURN</c> and <c>RETURN VOID</c>. VOID is an
        /// expression node in the new tree and a token of the statement in ANTLR's (<c>Void=VOID</c>).
        /// </summary>
        protected static XsNode ReturnExpression(XsOrigin o, XS.ReturnStatementSyntax r, out bool isVoid)
        {
            isVoid = r.Expression switch
            {
                XS.PredefinedTypeSyntax v => o.Token(v.Keyword).Type == XSharpLexer.VOID,
                XS.NameExpressionSyntax vn => o.Token(vn.Identifier).Type == XSharpLexer.VOID,
                _ => false
            };
            return isVoid ? null : o.NodeOpt(r.Expression);
        }

        /// <summary>
        /// Is the node inside a codeblock or a lambda: an enclosing side object of a codeblock or lambda expression (ANTLR's
        /// <c>IsInLambdaOrCodeBlock</c>, a <c>codeblock</c> parent context, which the bridge builds only for these two).
        /// </summary>
        internal static bool IsInLambdaOrCodeBlock(XsNode n)
        {
            for (var p = n.Parent; p != null; p = p.Parent)
            {
                if (p.Kind is XsSyntaxKind.CodeblockExpression or XsSyntaxKind.LambdaExpression)
                {
                    return true;
                }
            }
            return false;
        }

        /// <summary>Is the expression <c>SELF</c> (ANTLR's <c>primaryExpression</c> over a <c>selfExpression</c>)?</summary>
        internal static bool IsSelfPrimary(XsNode e)
        {
            if (e == null)
            {
                return false;
            }
            var o = e.Origin;
            var token = o.Red<XS.ExpressionSyntax>() switch
            {
                XS.NameExpressionSyntax n => o.Token(n.Identifier),
                XS.PredefinedTypeSyntax p => o.Token(p.Keyword),
                XS.IdentifierNameSyntax i => o.Token(i.Identifier),
                _ => null
            };
            return token?.Type == XSharpLexer.SELF;
        }

        /// <summary>
        /// The literal token of a literal expression, also in parentheses (the last expression of the list); null for any other
        /// expression (ANTLR's <c>GetLiteralToken</c>).
        /// </summary>
        internal static IToken ExpressionLiteralToken(XsNode e)
        {
            if (e == null)
            {
                return null;
            }
            var o = e.Origin;
            switch (o.Red<XS.ExpressionSyntax>())
            {
                case XS.LiteralExpressionSyntax lit:
                    return o.Token(lit.Token);
                case XS.ParenthesizedExpressionSyntax pe:
                    return ExpressionLiteralToken(o.Node(pe.Expressions[pe.Expressions.Count - 1]));
                default:
                    return null;
            }
        }

        protected virtual void LowerReturn(XsNode n)
        {
            var o = n.Origin;
            var r = o.Red<XS.ReturnStatementSyntax>();
            n.SetSequencePoint(o.Node(r.Eos));
            var expr = ReturnExpression(o, r, out var isVoid)?.Get<ExpressionSyntax>();
            var ent = CurrentMember;
            if (isVoid && ent != null && !ent.Data.MustBeVoid)
            {
                expr = GenerateLiteral(0);
            }
            // / vo9 is handled in the Subclass
            n.Put(GenerateReturn(expr, false, o.Token(r.ReturnKeyword)));
        }

        private void LowerYield(XsNode n)
        {
            var o = n.Origin;
            var y = o.Red<XS.YieldStatementSyntax>();
            SyntaxKind kind;
            ExpressionSyntax arg;
            SyntaxToken token;
            n.SetSequencePoint(o.Node(y.Eos));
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
                arg = o.NodeOpt(y.Expression)?.Get<ExpressionSyntax>();
                token = o.Token(y.ReturnKeyword).SyntaxKeyword();
            }
            n.Put(_syntaxFactory.YieldStatement(kind, attributeLists: default,
                                    o.Token(y.YieldKeyword).SyntaxKeyword(), token, arg,
                SyntaxFactory.SemicolonToken));
        }

        /// <summary>The expressions' side objects of a <c>?</c> or <c>??</c> statement.</summary>
        protected static List<XsNode> QoutExpressions(XsOrigin o, XS.QoutStatementSyntax q)
        {
            var exprs = new List<XsNode>(q.Expressions.Count);
            foreach (var e in q.Expressions)
            {
                exprs.Add(o.Node(e));
            }
            return exprs;
        }

        protected virtual void LowerQout(XsNode n)
        {
            var o = n.Origin;
            var q = o.Red<XS.QoutStatementSyntax>();
            var qTok = o.Token(q.QuestionToken);
            var exprs = QoutExpressions(o, q);
            ArgumentSyntax arg;
            ExpressionSyntax expr;
            // If Runtime included
            // Simply generate call to Functions.QOut or QQOut
            // This is done in VOTreeTransForm
            n.SetSequencePoint(o.Node(q.Eos));
            if (!(exprs.Count > 0))
            {
                if (qTok.Type == XP.QMARK)
                {
                    expr = GenerateMethodCall(SystemQualifiedNames.WriteLine);
                    n.Put(GenerateExpressionStatement(expr, n));
                }
                else
                {
                    n.Put(GenerateEmptyStatement());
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
                n.Put(GenerateExpressionStatement(expr, n));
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

        protected virtual void LowerJump(XsNode n)
        {
            var o = n.Origin;
            JumpParts(o, out var keyword, out var expression, out var eos);
            var key = o.Token(keyword);
            n.SetSequencePoint(o.Node(eos));
            switch (key.Type)
            {
                case XP.EXIT:
                    n.Put(_syntaxFactory.BreakStatement(attributeLists: default, key.SyntaxKeyword(),
                        SyntaxFactory.SemicolonToken));
                    break;
                case XP.LOOP:
                    n.Put(_syntaxFactory.ContinueStatement(attributeLists: default, key.SyntaxKeyword(),
                        SyntaxFactory.SemicolonToken));
                    break;
                case XP.BREAK:
                    // Error already handled in ParseErrorAnalysis
                    break;
                case XP.THROW:
                    n.Put(_syntaxFactory.ThrowStatement(attributeLists: default, key.SyntaxKeyword(),
                        o.NodeOpt(expression).Get<ExpressionSyntax>(),
                        SyntaxFactory.SemicolonToken));
                    break;

            }
        }

        private void LowerNop(XsNode n)
        {
            n.SetSequencePoint(n.Origin.Node(n.Origin.Red<XS.NopStatementSyntax>().Eos));
            n.Put(GenerateEmptyStatement());
        }

        private void LowerDo(XsNode n)
        {
            var o = n.Origin;
            var d = o.Red<XS.DoStatementSyntax>();
            var id = o.Node(d.Identifier, d.MKeyword.Node != null ? d.MKeyword : d.Identifier);
            var argListContext = o.Token(d.WithKeyword) != null ? o.OwnNode(XsRole.DoArguments) : null;
            // the name without M-> (ANTLR's varidentifierName Id=identifierName, one token)
            var name = o.Token(d.Identifier).Text;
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
                        n.MarkHasRefArguments();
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
            n.Put(GenerateExpressionStatement(expr, n));
        }

        #endregion

        #region Blocks

        /// <summary>
        /// The statements' side objects of a statement block: one per statement, except an empty UDC statement that the bridge folds
        /// into the end of statement before it.
        /// </summary>
        internal static List<XsNode> BlockStatements(XsOrigin o)
        {
            var b = o.Red<XS.StatementBlockSyntax>();
            var stmts = new List<XsNode>(b.Statements.Count);
            foreach (var s in b.Statements)
            {
                var stmt = s is XS.UdcStatementSyntax u && u.Tokens.Count == 0
                    ? o.TryNode(s)
                    : o.Node(s);
                if (stmt != null)
                {
                    stmts.Add(stmt);
                }
            }
            return stmts;
        }

        private void LowerStatementBlock(XsNode n)
        {
            var stmtContexts = BlockStatements(n.Origin);
            List<StatementSyntax> statements = new List<StatementSyntax>();
            if (stmtContexts.Count > 0)
            {
                n.SetSequencePoint(stmtContexts[0].Stop);
            }
            foreach (var stmtCtx in stmtContexts)
            {
                // Sometimes we generate more than 1 C# statement for a xBase statement
                if (stmtCtx.CsNode is Microsoft.CodeAnalysis.Syntax.InternalSyntax.SyntaxList<StatementSyntax> list)
                {
                    for (int i = 0; i < list.Count; i++)
                    {
                        var stmt = list[i];
                        statements.Add(stmt);
                    }
                }
                else
                {
                    statements.Add(stmtCtx.Get<StatementSyntax>());
                }
            }
            if (CurrentMember != null && CurrentMember.Data.HasDimVar)
            {
                // Check for LOCAL DIM arrays and change them to Fixed statements
                statements = CheckForLocalDimArrays(statements);
            }
            n.Put(MakeBlock(statements));
        }

        private void LowerWith(XsNode n)
        {
            var o = n.Origin;
            var w = o.Red<XS.WithStatementSyntax>();
            // the name of the WITH variable is state the transformation sets in EnterWithBlock (moves with the Enter methods)
            var varName = ((XP.WithBlockContext)n.Context).VarName;
            var stmts = new List<StatementSyntax>();
            var expr = o.Node(w.Expression).Get<ExpressionSyntax>();
            if (w.Type != null)
            {
                expr = MakeCastTo(o.Node(w.Type).Get<TypeSyntax>(), expr);
            }
            var declstmt = GenerateLocalDecl(varName, _impliedType, expr);
            if (_options.Dialect == XSharpDialect.FoxPro)
            {
                // For FoxPro we add a Push of the local to stack in the runtime
                // and at the end of the block we pop that variable back off
                // by doing that the variable is also available in code called from within the block
                // we could only do that when external code is called. That is an optimization that we can do later.
                // to make sure that that happens we also add a try finally
                // begin scope
                // local oWithObj := <Expression>
                //    try
                //       push oWithObj
                //       [original block]
                //    finally
                //       pop
                //    end try
                // end scope
                var args = MakeArgumentList(MakeArgument(GenerateSimpleName(varName)));
                var mcall = GenerateMethodCall(ReservedNames.FoxPushWithBlock, args, true);
                stmts.Add(GenerateExpressionStatement(mcall, n, true));
                BlockSyntax block = o.Node(w.Block).Get<BlockSyntax>();
                stmts.AddRange(block.Statements.Nodes);
                var tryblock = MakeBlock(stmts);
                stmts.Clear();
                mcall = GenerateMethodCall(ReservedNames.FoxPopWithBlock, true);
                stmts.Add(GenerateExpressionStatement(mcall, n, true));
                var finallyblock = MakeBlock(stmts);
                var finkwd = SyntaxFactory.MakeToken(SyntaxKind.FinallyKeyword);
                var trykwd = SyntaxFactory.MakeToken(SyntaxKind.TryKeyword);
                var finallyClause = _syntaxFactory.FinallyClause(finkwd, finallyblock);
                var trystmt = _syntaxFactory.TryStatement(default, trykwd, tryblock, default, finallyClause);
                stmts.Clear();
                stmts.Add(declstmt);
                stmts.Add(trystmt);
            }
            else
            {
                stmts.Add(declstmt);
                BlockSyntax block = o.Node(w.Block).Get<BlockSyntax>();
                stmts.AddRange(block.Statements.Nodes);
            }
            n.Put(MakeBlock(stmts));
        }

        private void LowerSwitch(XsNode n)
        {
            var o = n.Origin;
            var sw = o.Red<XS.SwitchStatementSyntax>();
            n.SetSequencePoint(o.Node(sw.Eos));
            var sections = _pool.Allocate<SwitchSectionSyntax>();
            var emptyLabels = _pool.Allocate<SwitchLabelSyntax>();
            int count = sw.Sections.Count;
            for (int iSection = 0; iSection < count; iSection++)
            {
                var section = sw.Sections[iSection];
                var switchBlkCtx = o.Node(section);
                // check for block with empty statement list
                // And concatenate it with the next switch block
                // but not the last block
                var sectionSyntax = switchBlkCtx.Get<SwitchSectionSyntax>();
                if (sectionSyntax.Statements.Count == 0 && iSection != count - 1)
                {
                    emptyLabels.Add(sectionSyntax.Labels[0]);
                }
                else
                {
                    if (emptyLabels.Count != 0)
                    {
                        // create new labels for sectionSyntax that include the preceding labels
                        emptyLabels.Add(sectionSyntax.Labels[0]);
                        sectionSyntax = _syntaxFactory.SwitchSection(emptyLabels, sectionSyntax.Statements);
                    }
                    if (ContainsExitStatement(BlockStatements(o, section.Block)))
                    {
                        sectionSyntax = sectionSyntax.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_ExitInsideSwitchStatementNotAllowed));
                    }
                    sections.Add(sectionSyntax);
                    emptyLabels.Clear();
                }
            }

            StatementSyntax switchStmt = _syntaxFactory.SwitchStatement(
                attributeLists: default,
                o.Token(sw.SwitchKeyword).SyntaxKeyword(),
                SyntaxFactory.OpenParenToken,
                o.Node(sw.Expression).Get<ExpressionSyntax>(),
                SyntaxFactory.CloseParenToken,
                SyntaxFactory.OpenBraceToken,
                sections,
                SyntaxFactory.CloseBraceToken);

            n.Put(switchStmt);
            _pool.Free(sections);
            _pool.Free(emptyLabels);
        }

        /// <summary>The statements' side objects of a child statement block of the node.</summary>
        private static List<XsNode> BlockStatements(XsOrigin o, XS.StatementBlockSyntax block)
            => BlockStatements(o.Node(block).Origin);

        /// <summary>
        /// The statement forms the ANTLR type tests of <c>ContainsExitStatement</c> and <c>NeedsBreak</c> tell apart, from the kind
        /// of a statement's side object.
        /// </summary>
        internal enum StatementShape
        {
            Other,
            /// <summary><c>jumpStmt</c>: EXIT, LOOP, BREAK, THROW.</summary>
            Jump,
            /// <summary><c>returnStmt</c>.</summary>
            Return,
            /// <summary>An <c>ILoopStmtContext</c>: DO WHILE, REPEAT, FOR, FOREACH.</summary>
            Loop,
            /// <summary>An <c>IBlockStmtContext</c> that is no loop: BEGIN LOCK/USING/FIXED/SCOPE/(UN)CHECKED/UNSAFE, WITH, BEGIN SEQUENCE, TRY.</summary>
            Block,
            /// <summary><c>ifStmt</c>.</summary>
            If,
            /// <summary><c>caseStmt</c>.</summary>
            Case,
            /// <summary><c>switchStmt</c>.</summary>
            Switch,
        }

        /// <summary>The form of a statement (<see cref="StatementShape"/>) by the kind of its side object.</summary>
        internal static StatementShape ShapeOf(XsNode stmt)
        {
            switch (stmt.Kind)
            {
                case XsSyntaxKind.ExitStatement:
                case XsSyntaxKind.LoopStatement:
                case XsSyntaxKind.BreakStatement:
                case XsSyntaxKind.ThrowStatement:
                    return StatementShape.Jump;
                case XsSyntaxKind.ReturnStatement:
                    return StatementShape.Return;
                case XsSyntaxKind.DoWhileStatement:
                case XsSyntaxKind.RepeatStatement:
                case XsSyntaxKind.ForStatement:
                case XsSyntaxKind.ForeachStatement:
                    return StatementShape.Loop;
                case XsSyntaxKind.LockStatement:
                case XsSyntaxKind.UsingStatement:
                case XsSyntaxKind.FixedStatement:
                case XsSyntaxKind.ScopeStatement:
                case XsSyntaxKind.CheckedStatement:
                case XsSyntaxKind.UncheckedStatement:
                case XsSyntaxKind.UnsafeStatement:
                case XsSyntaxKind.WithStatement:
                case XsSyntaxKind.SequenceStatement:
                case XsSyntaxKind.TryStatement:
                    return StatementShape.Block;
                case XsSyntaxKind.IfStatement:
                    return StatementShape.If;
                case XsSyntaxKind.DoCaseStatement:
                    return StatementShape.Case;
                case XsSyntaxKind.SwitchStatement:
                    return StatementShape.Switch;
                default:
                    return StatementShape.Other;
            }
        }

        /// <summary>The statement block of a loop or block statement (<see cref="StatementShape.Loop"/>, <see cref="StatementShape.Block"/>): ANTLR's <c>IBlockStmtContext.Statements</c>.</summary>
        internal static XS.StatementBlockSyntax BodyOf(XsOrigin o)
        {
            switch (o.Red<XS.XsSyntaxNode>())
            {
                case XS.DoWhileStatementSyntax w:
                    return w.Statements;
                case XS.RepeatStatementSyntax r:
                    return r.Block;
                case XS.ForStatementSyntax f:
                    return f.Statements;
                case XS.ForeachStatementSyntax fe:
                    return fe.Statements;
                case XS.BlockStatementSyntax b:
                    return b.Block;
                case XS.WithStatementSyntax w:
                    return w.Block;
                case XS.SequenceStatementSyntax s:
                    return s.Block;
                default:
                    return ((XS.TryStatementSyntax)o.Red<XS.XsSyntaxNode>()).Block;
            }
        }

        /// <summary>
        /// Is there an EXIT statement that is not inside a loop (not allowed in a SWITCH)? The checks of the context-based
        /// <c>ContainsExitStatement</c>, on the statements' side objects.
        /// </summary>
        internal static bool ContainsExitStatement(List<XsNode> stmts)
        {
            foreach (var stmt in stmts)
            {
                var o = stmt.Origin;
                switch (ShapeOf(stmt))
                {
                    case StatementShape.Jump:
                        JumpParts(o, out var keyword, out _, out _);
                        if (o.Token(keyword).Type == XP.EXIT)
                            return true;
                        return false;

                    case StatementShape.Loop:
                        // FOR , DO WHILE etc may have EXIT
                        continue;

                    case StatementShape.Block:
                        // This includes TRY and SEQUENCE !
                        if (ContainsExitStatement(BlockStatements(o, BodyOf(o))))
                            return true;
                        return false;

                    case StatementShape.If:
                        var ifs = o.Red<XS.IfStatementSyntax>();
                        if (ContainsExitStatement(BlockStatements(o, ifs.Statements)))
                            return true;
                        foreach (var ei in ifs.ElseIfClauses)
                        {
                            if (ContainsExitStatement(BlockStatements(o, ei.Statements)))
                                return true;
                        }
                        return false;

                    case StatementShape.Case:
                        foreach (var c in o.Red<XS.DoCaseStatementSyntax>().CaseClauses)
                        {
                            if (ContainsExitStatement(BlockStatements(o, c.Statements)))
                                return true;
                        }
                        return false;
                }
            }
            return false;
        }

        /// <summary>
        /// Does a SWITCH block need a BREAK after its statements: the checks of the context-based <c>NeedsBreak</c>, on the
        /// statements' side objects (only the last statement counts).
        /// </summary>
        internal static bool NeedsBreak(List<XsNode> stmts, bool inSideLoop = false)
        {
            if (stmts.Count == 0)
                return true;
            var stmt = stmts[stmts.Count - 1];
            var o = stmt.Origin;
            bool hasdefault;
            switch (ShapeOf(stmt))
            {
                case StatementShape.Return:
                    return false;

                case StatementShape.Jump:
                    JumpParts(o, out var keyword, out _, out _);
                    switch (o.Token(keyword).Type)
                    {
                        case XP.THROW:
                        case XP.BREAK:
                            return false;
                        case XP.EXIT when !inSideLoop:
                        case XP.LOOP when !inSideLoop:
                            return false;
                    }
                    return true;

                case StatementShape.If:
                    var ifs = o.Red<XS.IfStatementSyntax>();
                    if (NeedsBreak(BlockStatements(o, ifs.Statements)))
                        return true;
                    foreach (var ei in ifs.ElseIfClauses)
                    {
                        if (NeedsBreak(BlockStatements(o, ei.Statements)))
                            return true;
                    }
                    // No Else, so there is at least one block that does not end with a RETURN etc.
                    if (ifs.ElseClause == null)
                    {
                        return true;
                    }
                    return NeedsBreak(BlockStatements(o, ifs.ElseClause.Statements));

                case StatementShape.Case:
                    var dc = o.Red<XS.DoCaseStatementSyntax>();
                    foreach (var c in dc.CaseClauses)
                    {
                        if (NeedsBreak(BlockStatements(o, c.Statements)))
                            return true;
                    }
                    // There is no otherwise
                    if (dc.OtherwiseClause != null)
                    {
                        return NeedsBreak(BlockStatements(o, dc.OtherwiseClause.Statements));
                    }
                    return true;

                case StatementShape.Loop:
                case StatementShape.Block:
                    return NeedsBreak(BlockStatements(o, BodyOf(o)));

                case StatementShape.Switch:
                    hasdefault = false;
                    foreach (var section in o.Red<XS.SwitchStatementSyntax>().Sections)
                    {
                        var sectionStmts = BlockStatements(o, section.Block);
                        if (sectionStmts.Count > 0 && NeedsBreak(sectionStmts))
                            return true;
                        if (o.Token(section.OtherwiseKeyword.Node != null ? section.OtherwiseKeyword : section.CaseKeyword).Type == XP.OTHERWISE)
                            hasdefault = true;
                    }
                    // There is no otherwise
                    return !hasdefault;

            }
            return true;
        }

        private void LowerSwitchBlock(XsNode n)
        {
            var o = n.Origin;
            var s = o.Red<XS.SwitchSectionSyntax>();
            var labels = _pool.Allocate<SwitchLabelSyntax>();
            var kw = o.Token(s.OtherwiseKeyword.Node != null ? s.OtherwiseKeyword : s.CaseKeyword).SyntaxKeyword();
            var colon = SyntaxFactory.ColonToken;
            n.SetSequencePoint(o.Node(s.Eos));
            var whenexpr = o.NodeOpt(s.Filter);
            SwitchLabelSyntax label;
            if (kw.Kind == SyntaxKind.CaseKeyword)
            {
                if (s.Value != null)
                {
                    var expr = o.Node(s.Value).Get<ExpressionSyntax>();
                    if (whenexpr != null)
                    {
                        var whenClause = _syntaxFactory.WhenClause(o.Token(s.WhenKeyword).SyntaxKeyword(), whenexpr.Get<ExpressionSyntax>());
                        var pattern = _syntaxFactory.ConstantPattern(expr);
                        label = _syntaxFactory.CasePatternSwitchLabel(kw, pattern, whenClause, colon);
                    }
                    else
                    {
                        label = _syntaxFactory.CaseSwitchLabel(kw, expr, colon);
                    }
                }
                else
                {
                    VariableDesignationSyntax designation = GetDesignation(o.Node(s.Identifier, s.Identifier));
                    var type = o.Node(s.Type).Get<TypeSyntax>();
                    var node = _syntaxFactory.DeclarationPattern(type, designation);
                    WhenClauseSyntax whenClause = null;
                    if (whenexpr != null)
                    {
                        whenClause = _syntaxFactory.WhenClause(o.Token(s.WhenKeyword).SyntaxKeyword(), whenexpr.Get<ExpressionSyntax>());
                    }
                    label = _syntaxFactory.CasePatternSwitchLabel(kw, node, whenClause, colon);
                }
            }
            else
            {
                label = _syntaxFactory.DefaultSwitchLabel(kw, SyntaxFactory.ColonToken);
            }
            labels.Add(label);
            var stmts = _pool.Allocate<StatementSyntax>();
            var blockStmts = BlockStatements(o, s.Block);
            if (blockStmts.Count > 0)
            {
                stmts.Add(o.Node(s.Block).Get<BlockSyntax>());
                if (NeedsBreak(blockStmts))
                {
                    var brk = _syntaxFactory.BreakStatement(attributeLists: default, SyntaxFactory.MakeToken(SyntaxKind.BreakKeyword),
                        SyntaxFactory.SemicolonToken);
                    brk.XGenerated = true;
                    brk.XNode = blockStmts[blockStmts.Count - 1].LinkTarget();
                    stmts.Add(brk);
                }
            }
            n.Put(_syntaxFactory.SwitchSection(labels, stmts));
            _pool.Free(labels);
            _pool.Free(stmts);
        }

        private void LowerTry(XsNode n)
        {
            var o = n.Origin;
            var tr = o.Red<XS.TryStatementSyntax>();
            // Add default Catch block for try stmt without catch blocks
            n.SetSequencePoint(o.Node(tr.Eos));
            var catchBlocks = new List<IXParseTree>(tr.Catches.Count);
            foreach (var c in tr.Catches)
            {
                catchBlocks.Add(o.Node(c));
            }
            var finBlock = tr.Finally == null ? null : o.Node(tr.Finally.Block);
            if (catchBlocks.Count == 0 && finBlock == null)
            {
                // the default CATCH has no node in the new tree: it is lowered from generated contexts, as on the ANTLR path, in the
                // statement's context (the facts of the generated catch clause read their parents)
                var context = (XP.TryStmtContext)n.Context;
                var stop = n.Stop;
                var cb = FixPosition(new XP.CatchBlockContext(context, 0), stop);
                cb.StmtBlk = FixPosition(new XP.StatementBlockContext(cb, 0), stop);
                this.ExitStatementBlock(cb.StmtBlk);
                this.ExitCatchBlock(cb);
                context._CatchBlock.Add(cb);
                catchBlocks.Add(cb);
            }
            var catches = _pool.Allocate<CatchClauseSyntax>();
            foreach (var catchCtx in catchBlocks)
            {
                catches.Add(catchCtx.Get<CatchClauseSyntax>());
            }
            var trykwd = o.Token(tr.TryKeyword).SyntaxKeyword();
            var f = tr.Finally == null ? null : o.Token(tr.Finally.FinallyKeyword);
            var finkwd = f?.SyntaxKeyword();
            if (f != null && finBlock != null)
            {
                finBlock.Start = f;
            }
            StatementSyntax tryStmt = _syntaxFactory.TryStatement(
                attributeLists: default,
                trykwd,
                o.Node(tr.Block).Get<BlockSyntax>(),
                catches,
                finBlock == null ? null : _syntaxFactory.FinallyClause(finkwd,
                    finBlock.Get<BlockSyntax>()));
            _pool.Free(catches);
            n.Put(tryStmt);
        }

        private void LowerCatch(XsNode n)
        {
            var o = n.Origin;
            var c = o.Red<XS.CatchClauseSyntax>();
            n.SetSequencePoint(o.Node(c.Eos));
            CatchDeclarationSyntax decl = null;
            var hasId = o.Token(c.Identifier) != null;
            if (c.Type != null || hasId)
            {
                SyntaxToken id = null;
                TypeSyntax type;
                if (hasId)
                {
                    id = o.Node(c.Identifier, c.MKeyword.Node != null ? c.MKeyword : c.Identifier).Get<SyntaxToken>();
                }
                if (c.Type != null)
                {
                    type = o.Node(c.Type).Get<TypeSyntax>();
                }
                else
                {
                    type = GenerateQualifiedName(SystemQualifiedNames.Exception);
                }
                decl = _syntaxFactory.CatchDeclaration(
                    SyntaxFactory.OpenParenToken,
                    type,
                    id,
                    SyntaxFactory.CloseParenToken);
            }
            CatchFilterClauseSyntax filter = null;
            if (c.Filter != null)
            {
                filter = _syntaxFactory.CatchFilterClause(
                    o.Token(c.WhenKeyword).SyntaxKeyword(),
                    SyntaxFactory.OpenParenToken,
                    o.Node(c.Filter).Get<ExpressionSyntax>(),
                    SyntaxFactory.CloseParenToken);
            }

            n.Put(_syntaxFactory.CatchClause(SyntaxFactory.MakeToken(SyntaxKind.CatchKeyword),
                decl,
                filter,
                o.Node(c.Block).Get<BlockSyntax>()));
        }

        private void LowerBlock(XsNode n)
        {
            var o = n.Origin;
            var bs = o.Red<XS.BlockStatementSyntax>();
            n.SetSequencePoint(o.Node(bs.Eos));
            StatementSyntax node = null;
            IToken token = o.Token(bs.Keyword);
            var block = o.Node(bs.Block);
            if (token != null)
            {
                switch (token.Type)
                {
                    case XP.SCOPE:
                        node = block.Get<BlockSyntax>();
                        break;
                    case XP.LOCK:
                        node = MakeLock(o.Node(bs.Expression).Get<ExpressionSyntax>(),
                            block.Get<BlockSyntax>(), token);
                        break;
                    case XP.UNSAFE:
                        node = _syntaxFactory.UnsafeStatement(attributeLists: default, token.SyntaxKeyword(),
                            block.Get<BlockSyntax>());
                        break;
                    case XP.CHECKED:
                    case XP.UNCHECKED:
                        var kind = token.Type == XP.CHECKED ? SyntaxKind.CheckedStatement : SyntaxKind.UncheckedStatement;
                        node = _syntaxFactory.CheckedStatement(kind, attributeLists: default,
                            token.SyntaxKeyword(),
                            block.Get<BlockSyntax>());
                        break;
                    case XP.FIXED:
                        node = _syntaxFactory.FixedStatement(attributeLists: default, token.SyntaxKeyword(),
                               SyntaxFactory.OpenParenToken,
                               o.NodeOpt(bs.Declaration)?.Get<VariableDeclarationSyntax>(),
                               SyntaxFactory.CloseParenToken,
                            block.Get<BlockSyntax>());
                        break;
                    case XP.USING:
                        node = _syntaxFactory.UsingStatement(attributeLists: default,
                               awaitKeyword: o.Token(bs.AwaitKeyword)?.SyntaxKeyword(),
                               token.SyntaxKeyword(),
                               SyntaxFactory.OpenParenToken,
                               o.NodeOpt(bs.Declaration)?.Get<VariableDeclarationSyntax>(),
                               bs.Declaration != null ? null : o.NodeOpt(bs.Expression)?.Get<ExpressionSyntax>(),
                               SyntaxFactory.CloseParenToken,
                               block.Get<BlockSyntax>());
                        break;
                    default:
                        // what else;
                        break;
                }
            }
            if (node != null)
            {
                n.Put(node);
            }
        }

        #endregion

        #region Local declarations

        private void LowerDeclarationStmt(XsNode n)
        {
            n.PutList(n.Origin.OwnNode(XsRole.Declaration).GetList<StatementSyntax>());
        }

        /// <summary>
        /// LOCAL, STATIC LOCAL: the declarators' <c>localvar</c> side objects. A <c>localvar</c> itself is still lowered from its context
        /// (<see cref="VisitLocalvar"/>, not moved to the new tree yet): the type propagated from the next declarator and the
        /// corrections of the runtime dialects are written to the context, and the binder reads them there.
        /// </summary>
        private void LowerCommonLocalDecl(XsNode n)
        {
            var o = n.Origin;
            var ld = o.Red<XS.LocalDeclarationStatementSyntax>();
            n.SetSequencePoint();
            var localVars = new List<XsNode>(ld.Declarators.Count);
            foreach (var d in ld.Declarators)
            {
                var lv = o.Node(d);
                localVars.Add(lv);
                lv.SetSequencePoint();
                VisitLocalvar((XP.LocalvarContext)lv.Context);
            }
            // do not make a block, otherwise locals will be scoped to that block!
            n.PutList(MakeList<StatementSyntax>(localVars));
        }

        private void LowerVarLocalDecl(XsNode n)
        {
            var o = n.Origin;
            var ld = o.Red<XS.LocalDeclarationStatementSyntax>();
            n.SetSequencePoint();
            var impliedVars = new List<XsNode>(ld.Declarators.Count);
            foreach (var d in ld.Declarators)
            {
                impliedVars.Add(o.Node(d));
            }
            // do not make a block, otherwise locals will be scoped to that block!
            n.PutList(MakeList<StatementSyntax>(impliedVars));
        }

        /// <summary>The name of a VAR, LOCAL IMPLIED or USING VAR declarator (with M-> when written), from the node or the context.</summary>
        protected static IXParseTree ImpliedvarId(XP.ImpliedvarContext context)
            => context.XsOrigin == null ? context.Id : ImpliedvarId(context.XsOrigin);

        /// <summary>The side object of the name of a VAR, LOCAL IMPLIED or USING VAR declarator (with M-> when written).</summary>
        private static XsNode ImpliedvarId(XsOrigin o)
        {
            var d = o.Red<XS.VariableDeclaratorSyntax>();
            return o.Node(d.Identifier, d.MKeyword.Node != null ? d.MKeyword : d.Identifier);
        }

        /// <summary>
        /// VAR, LOCAL IMPLIED, USING VAR: a declarator. STATIC and USING are read from the declaration statement, the node of the
        /// <c>varLocalDecl</c> parent.
        /// </summary>
        private void LowerImpliedvar(XsNode n)
        {
            var o = n.Origin;
            var d = o.Red<XS.VariableDeclaratorSyntax>();
            var po = n.Parent.Origin;
            var ld = po.Red<XS.LocalDeclarationStatementSyntax>();
            bool isConst = false;
            foreach (var mod in d.Modifiers)
            {
                isConst |= o.Token(mod).Type == XSharpLexer.CONST;
            }
            bool isStatic = false;
            foreach (var k in ld.Keywords)
            {
                isStatic |= po.Token(k).Type == XSharpLexer.STATIC;
            }
            var usingKwd = po.Token(ld.UsingKeyword);
            bool isUsing = usingKwd != null;
            n.SetSequencePoint();
            var variables = _pool.AllocateSeparated<VariableDeclaratorSyntax>();
            var id = ImpliedvarId(o);
            // the text of ANTLR's varidentifier: M. and the name, without trivia
            var name = o.Token(d.MKeyword)?.Text + o.Token(d.MDotToken)?.Text + o.Token(d.Identifier).Text;
            var field = CurrentMember?.Data.GetField(name);
            if (field != null && !field.IsLocal)
            {
                ParseErrors.Add(new ParseErrorData(n, ErrorCode.ERR_MemvarFieldWithSameName, name));
            }
            var expression = o.NodeOpt(d.Initializer);
            var variable = _syntaxFactory.VariableDeclarator(id.Get<SyntaxToken>(), null,
                (expression == null) ? null :
                _syntaxFactory.EqualsValueClause(SyntaxFactory.EqualsToken, expression.Get<ExpressionSyntax>()));
            n.Put(variable);
            variables.Add(variable);
            if (isConst)
                ParseErrors.Add(new ParseErrorData(n, ErrorCode.ERR_ImplicitlyTypedVariableCannotBeConst));
            if (isStatic)
                ParseErrors.Add(new ParseErrorData(n, ErrorCode.ERR_ImplicitlyTypedVariableCannotBeStatic));
            n.Put(_syntaxFactory.LocalDeclarationStatement(
                        attributeLists: default,
                        awaitKeyword: null,
                        usingKeyword: isUsing ? usingKwd.SyntaxKeyword() : null,
                        modifiers: default,
                _syntaxFactory.VariableDeclaration(_impliedType, variables),
                SyntaxFactory.SemicolonToken));
            _pool.Free(variables);
        }

        /// <summary>
        /// The assignment of a deconstruction (VAR (a, b) := ..., LOCAL (a AS INT, b AS STRING) := ...): an assignment to a
        /// declaration expression in the new tree, a local declaration in ANTLR's.
        /// </summary>
        private static XS.AssignmentExpressionSyntax DesignationAssignment(XsOrigin o)
            => (XS.AssignmentExpressionSyntax)o.Red<XS.ExpressionStatementSyntax>().Expressions[0];

        private void LowerVarLocalDesignation(XsNode n)
        {
            var o = n.Origin;
            var asg = DesignationAssignment(o);
            n.SetSequencePoint();
            var memberinit = _syntaxFactory.AssignmentExpression(
                SyntaxKind.SimpleAssignmentExpression,
                o.Node(asg.Left).Get<ExpressionSyntax>(),
                SyntaxFactory.EqualsToken,
                o.Node(asg.Right).Get<ExpressionSyntax>());
            var decl = GenerateExpressionStatement(memberinit, n);
            n.PutList(MakeList<StatementSyntax>(decl));
        }

        private void LowerTypeLocalDesignation(XsNode n)
        {
            var o = n.Origin;
            var asg = DesignationAssignment(o);
            n.SetSequencePoint();
            var memberinit = _syntaxFactory.AssignmentExpression(
                SyntaxKind.SimpleAssignmentExpression,
                o.Node(asg.Left).Get<ExpressionSyntax>(),
                SyntaxFactory.EqualsToken,
                o.Node(asg.Right).Get<ExpressionSyntax>());
            var decl = GenerateExpressionStatement(memberinit, n);
            n.PutList(MakeList<StatementSyntax>(decl));
        }

        private void LowerDesignationTypeExpr(XsNode n)
        {
            var o = n.Origin;
            var de = o.Red<XS.DeclarationExpressionSyntax>();
            var args = _pool.AllocateSeparated<ArgumentSyntax>();
            foreach (var v in de.Variables)
            {
                if (args.Count > 0)
                    args.AddSeparator(SyntaxFactory.CommaToken);
                var expr = o.Node(v).Get<DeclarationExpressionSyntax>();
                args.Add(MakeArgument(expr));
            }
            n.Put(_syntaxFactory.TupleExpression(SyntaxFactory.OpenParenToken, args, SyntaxFactory.CloseParenToken));
            _pool.Free(args);
        }

        private void LowerLocalDesignation(XsNode n)
        {
            var o = n.Origin;
            var v = o.Red<XS.VariableDeclaratorSyntax>();
            VariableDesignationSyntax designation = GetDesignation(o.Node(v.Identifier,
                v.MKeyword.Node != null ? v.MKeyword : v.Identifier));
            var expression = _syntaxFactory.DeclarationExpression(o.Node(v.Type).Get<TypeSyntax>(), designation);
            n.Put(expression);
        }

        private void LowerDesignationExpr(XsNode n)
        {
            var o = n.Origin;
            var de = o.Red<XS.DeclarationExpressionSyntax>();
            var variables = _pool.AllocateSeparated<VariableDesignationSyntax>();
            foreach (var v in de.Variables)
            {
                if (variables.Count > 0)
                    variables.AddSeparator(SyntaxFactory.CommaToken);
                variables.Add(GetDesignation(o.Node(v.Identifier,
                    v.MKeyword.Node != null ? v.MKeyword : v.Identifier)));
            }
            var varDesign = _syntaxFactory.ParenthesizedVariableDesignation(SyntaxFactory.OpenParenToken, variables, SyntaxFactory.CloseParenToken);
            _pool.Free(variables);
            n.Put(_syntaxFactory.DeclarationExpression(_impliedType, varDesign));
        }

        /// <summary>BEGIN USING and BEGIN FIXED: the declaration.</summary>
        private void LowerVariableDeclaration(XsNode n)
        {
            var o = n.Origin;
            var v = o.Red<XS.VariableDeclarationSyntax>();
            var decls = new List<XsNode>(v.Declarators.Count);
            foreach (var d in v.Declarators)
            {
                decls.Add(o.Node(d));
            }
            n.Put(_syntaxFactory.VariableDeclaration(
                o.NodeOpt(v.Type)?.Get<TypeSyntax>() ?? (o.Token(v.VarKeyword) != null ? _impliedType : MissingType()),
                MakeSeparatedList<VariableDeclaratorSyntax>(decls)
                ));
        }

        private void LowerVariableDeclarator(XsNode n)
        {
            var o = n.Origin;
            var d = o.Red<XS.VariableDeclaratorSyntax>();
            var decl = _syntaxFactory.VariableDeclarator(
                o.Node(d.Identifier, d.MKeyword.Node != null ? d.MKeyword : d.Identifier).Get<SyntaxToken>(),
                null,
                _syntaxFactory.EqualsValueClause(SyntaxFactory.EqualsToken, o.Node(d.Initializer).Get<ExpressionSyntax>()));
            n.Put(decl);
        }

        private void LowerFieldStmt(XsNode n)
        {
            n.Put(n.Origin.OwnNode(XsRole.Declaration).Get<StatementSyntax>());
        }

        #endregion

        #region Attributes, parameters and type parameters

        /// <summary>The attribute lists of a declaration or parameter (a slot of its node: <see cref="XsOrigin.Items"/>).</summary>
        private void LowerAttributes(XsNode n)
        {
            var o = n.Origin;
            var attributeLists = _pool.Allocate<AttributeListSyntax>();
            foreach (var list in o.Items<XS.AttributeListSyntax>())
            {
                attributeLists.Add(o.Node(list).Get<AttributeListSyntax>());
            }
            n.PutList(attributeLists.ToList());
            _pool.Free(attributeLists);
        }

        /// <summary>
        /// A bracketed attribute block, without the attributes the transformation removed. A VO string block has no origin: it
        /// is parsed by ANTLR's parser in <see cref="ExitAttributeBlock"/>.
        /// </summary>
        private void LowerAttributeBlock(XsNode n)
        {
            var o = n.Origin;
            var list = o.Red<XS.AttributeListSyntax>();
            var attributes = _pool.AllocateSeparated<AttributeSyntax>();
            foreach (var a in list.Attributes)
            {
                var attr = o.Node(a);
                if (attr.IsRemovedAttribute)
                {
                    continue;
                }
                if (attributes.Count > 0)
                {
                    attributes.AddSeparator(SyntaxFactory.CommaToken);
                }
                attributes.Add(attr.Get<AttributeSyntax>());
            }
            n.Put(MakeAttributeList(
                o.NodeOpt(list.Target)?.Get<AttributeTargetSpecifierSyntax>(),
                attributes));
            _pool.Free(attributes);
        }

        // the parts removeAttribute reads and writes, from an attributes context (ANTLR path) or its side object

        /// <summary>The attribute blocks of an <c>attributes</c> context or of its side object.</summary>
        private static IEnumerable<IXParseTree> AttributeBlocks(IXParseTree attributes)
        {
            if (attributes is XsNode n)
            {
                var o = n.Origin;
                return o.Items<XS.AttributeListSyntax>().Select(list => (IXParseTree)o.Node(list)).ToList();
            }
            return ((XP.AttributesContext)attributes)._AttrBlk;
        }

        /// <summary>A VO string block (<c>String=BRACKETED_STRING_CONST</c>): its side object is a carrier, its attributes are parsed later.</summary>
        private static bool IsStringAttributeBlock(XsNode block)
            => block.Origin.Token(block.Origin.Red<XS.AttributeListSyntax>().OpenBracketToken).Type == XSharpLexer.BRACKETED_STRING_CONST;

        /// <summary>The attributes of an attribute block (none in a VO string block before it is parsed).</summary>
        private static IEnumerable<IXParseTree> BlockAttributes(IXParseTree block)
        {
            if (block is XsNode n)
            {
                if (IsStringAttributeBlock(n))
                {
                    return Array.Empty<IXParseTree>();
                }
                var o = n.Origin;
                return o.Red<XS.AttributeListSyntax>().Attributes.Select(a => (IXParseTree)o.Node(a)).ToList();
            }
            return ((XP.AttributeBlockContext)block)._Attributes;
        }

        /// <summary>The name of an attribute as ANTLR's <c>GetText()</c> gives it.</summary>
        private static string AttributeNameText(IXParseTree attr)
        {
            if (attr is XsNode n)
            {
                return TokenText(n.Origin, n.Origin.Red<XS.AttributeSyntax>().Name);
            }
            return ((XP.AttributeContext)attr).Name.GetText();
        }

        private static bool IsRemovedAttribute(IXParseTree attr)
            => attr is XsNode n ? n.IsRemovedAttribute : ((XP.AttributeContext)attr).Removed;

        private static void MarkAttributeRemoved(IXParseTree attr)
        {
            if (attr is XsNode n)
                n.MarkAttributeRemoved();
            else
                ((XP.AttributeContext)attr).Removed = true;
        }

        /// <summary>The result of an attribute block again, without the removed attributes; a VO string block gets an empty list.</summary>
        private void RelowerAttributeBlock(IXParseTree block)
        {
            if (block is not XsNode n)
            {
                PutAttributeBlock((XP.AttributeBlockContext)block);
            }
            else if (IsStringAttributeBlock(n))
            {
                // what PutAttributeBlock gives a string block: no attributes, no target
                var none = _pool.AllocateSeparated<AttributeSyntax>();
                n.Put(MakeAttributeList(null, none));
                _pool.Free(none);
            }
            else
            {
                LowerAttributeBlock(n);
            }
        }

        /// <summary>The attribute lists of an <c>attributes</c> context or of its side object again.</summary>
        private void RelowerAttributes(IXParseTree attributes)
        {
            if (attributes is XsNode n)
                LowerAttributes(n);
            else
                PutAttributes((XP.AttributesContext)attributes);
        }

        private void LowerAttributeTarget(XsNode n)
        {
            var o = n.Origin;
            PutAttributeTarget(n, o.Token(o.Red<XS.AttributeTargetSpecifierSyntax>().Identifier));
        }

        private void LowerAttribute(XsNode n)
        {
            var o = n.Origin;
            var a = o.Red<XS.AttributeSyntax>();
            var arguments = _pool.AllocateSeparated<AttributeArgumentSyntax>();
            if (a.ArgumentList != null)
            {
                foreach (var arg in a.ArgumentList.Arguments)
                {
                    if (arguments.Count != 0)
                    {
                        arguments.AddSeparator(SyntaxFactory.CommaToken);
                    }
                    arguments.Add(o.Node(arg).Get<AttributeArgumentSyntax>());
                }
            }
            n.Put(_syntaxFactory.Attribute(
                name: o.Node(a.Name).Get<NameSyntax>(),
                argumentList: MakeAttributeArgumentList(arguments)));
            _pool.Free(arguments);
        }

        /// <summary>An attribute argument: <c>Name := expression</c> (propertyAttributeParam) or an expression (exprAttributeParam).</summary>
        private void LowerAttributeParam(XsNode n)
        {
            var o = n.Origin;
            var arg = o.Red<XS.AttributeArgumentSyntax>();
            var expr = o.Node(arg.Expression).Get<ExpressionSyntax>();
            if (arg.Name != null)
            {
                n.Put(_syntaxFactory.AttributeArgument(
                    _syntaxFactory.NameEquals(o.Node(arg.Name).Get<IdentifierNameSyntax>(),
                        SyntaxFactory.EqualsToken),
                    null,
                    expr));
            }
            else
            {
                n.Put(_syntaxFactory.AttributeArgument(null, null, expr));
            }
        }

        /// <summary>The text of a node as ANTLR's <c>GetText()</c> gives it: its tokens without trivia.</summary>
        private static string TokenText(XsOrigin o, Microsoft.CodeAnalysis.SyntaxNode node)
        {
            var sb = new System.Text.StringBuilder();
            foreach (var t in node.DescendantTokens())
            {
                sb.Append(o.Token(t)?.Text);
            }
            return sb.ToString();
        }

        private void LowerGlobalAttributes(XsNode n)
        {
            var o = n.Origin;
            var list = o.Red<XS.GlobalAttributeDeclarationSyntax>().AttributeList;
            bool isAssembly = o.Token(list.Target.Identifier).Text.Equals("assembly", StringComparison.CurrentCultureIgnoreCase);
            var attributes = _pool.AllocateSeparated<AttributeSyntax>();
            foreach (var a in list.Attributes)
            {
                var attr = o.Node(a);
                if (attributes.Count > 0)
                {
                    attributes.AddSeparator(SyntaxFactory.CommaToken);
                }
                // wildcards in AssemblyFileVersion and AssemblyInformationalVersion (see ExitGlobalAttributes)
                if (isAssembly)
                {
                    var args = a.ArgumentList?.Arguments;
                    int count = args?.Count ?? 0;
                    ExpandVersionWildcard(attr, TokenText(o, a.Name), count, count > 0 ? o.Token(args.Value[0].GetFirstToken()) : null);
                }
                attributes.Add(attr.Get<AttributeSyntax>());
            }
            n.Put(MakeAttributeList(
                o.Node(list.Target).Get<AttributeTargetSpecifierSyntax>(),
                attributes));
            _pool.Free(attributes);
        }

        private void LowerGlobalAttributeTarget(XsNode n)
        {
            var o = n.Origin;
            PutGlobalAttributeTarget(n, o.Token(o.Red<XS.AttributeTargetSpecifierSyntax>().Identifier));
        }

        private static int ParameterCount(XsOrigin o) => o.Red<XS.ParameterListSyntax>().Parameters.Count;

        private static bool IsEllipsis(XsOrigin o, XS.ParameterSyntax p) => o.Token(p.Identifier)?.Type == XP.ELLIPSIS;

        /// <summary>
        /// The parameters; an untyped one outside CLIPPER and ACCESS/ASSIGN gets the type of the next typed parameter, else USUAL
        /// (see ExitParameterList).
        /// </summary>
        protected virtual void LowerParameterList(XsNode n)
        {
            var o = n.Origin;
            var ps = o.Red<XS.ParameterListSyntax>().Parameters;
            var @params = _pool.AllocateSeparated<ParameterSyntax>();
            for (int i = 0; i < ps.Count; i++)
            {
                var p = ps[i];
                var param = o.Node(p);
                var paramNode = param.Get<ParameterSyntax>();
                bool isClipper = CurrentMember?.Data.HasClipperCallingConvention ?? false;
                bool isProperty = CurrentMember?.Data.IsProperty ?? false;
                if (o.Token(p.AsKeyword) == null && !IsEllipsis(o, p) &&
                    !isClipper && !isProperty)
                {
                    var parType = "USUAL";
                    IXParseTree dt = null;
                    for (int j = i + 1; j < ps.Count; j++)
                    {
                        if (o.Token(ps[j].AsKeyword) != null)
                        {
                            dt = o.Node(ps[j].Type);
                            break;
                        }
                    }
                    if (dt != null)
                    {
                        parType = dt.GetText();
                        var type = dt.Get<TypeSyntax>();
                        paramNode = paramNode.Update(paramNode.AttributeLists, paramNode.Modifiers, type, paramNode.Identifier, paramNode.Default);
                    }
                    var callconv = "strict";
                    if (CurrentMember is XP.IMemberWithCC mcc && mcc.CC != null)
                    {
                        callconv = mcc.CC.GetText();
                    }
                    _parseErrors.Add(new ParseErrorData(param, ErrorCode.WRN_ParameterMustBeTyped, o.Token(p.Identifier).Text, callconv, parType));
                }

                if (@params.Count > 0)
                    @params.AddSeparator(SyntaxFactory.CommaToken);

                @params.Add(paramNode);
            }
            n.Put(_syntaxFactory.ParameterList(
                SyntaxFactory.OpenParenToken,
                @params,
                SyntaxFactory.CloseParenToken));
            _pool.Free(@params);
        }

        /// <summary>
        /// Is the side object of a parameter the first one of a <c>parameterList</c> (the ANTLR test: the parent is a
        /// <c>ParameterListContext</c> with an origin whose first parameter is this one)?
        /// </summary>
        internal static bool IsFirstOfParameterList(XsNode parameter)
        {
            if (parameter.Parent is not { Kind: XsSyntaxKind.ParameterList } list)
            {
                return false;
            }
            var lo = list.Origin;
            var ps = lo.Red<XS.ParameterListSyntax>().Parameters;
            return ps.Count > 0 && lo.Node(ps[0]) == parameter;
        }

        /// <summary>The first parameter, typed and without SELF, of a method with [Extension] gets SELF (<see cref="SetExtensionSelf"/>).</summary>
        private void LowerEnterParameter(XsNode n)
        {
            var o = n.Origin;
            var p = o.Red<XS.ParameterSyntax>();
            if (o.Token(p.SelfKeyword) == null && o.Token(p.AsKeyword) != null && IsFirstOfParameterList(n))
            {
                // the SELF is transformation state on the parameter's context, read by ParameterModifierTokens and MethodParts
                SetExtensionSelf((XP.ParameterContext)n.Context);
            }
        }

        /// <summary>
        /// The modifier tokens of a parameter (<see cref="ParameterModifierTokens(XP.ParameterDeclModsContext, bool)"/>) from the
        /// side object of its <c>parameterDeclMods</c>, whose origin is the parameter's node.
        /// </summary>
        private static List<IToken> ParameterModifierTokens(XsNode mods)
        {
            var mo = mods.Origin;
            if (mo.Red<Microsoft.CodeAnalysis.SyntaxNode>() is XS.LambdaParameterSyntax lp)
            {
                // a typed parameter of a lambda: no SELF and no attributes
                return new List<IToken> { mo.Token(lp.AsKeyword) ?? mo.Token(lp.Modifier) };
            }
            var p = mo.Red<XS.ParameterSyntax>();
            var self = mo.Token(p.SelfKeyword) ?? mods.Parent.ExtensionSelf;
            return ParameterModifierTokens(new[] { mo.Token(p.AsKeyword) }, self, mods.IsParams);
        }

        private void LowerParameterDeclMods(XsNode n)
        {
            PutParameterModifiers(n, ParameterModifierTokens(n));
        }

        private void LowerParameter(XsNode n)
        {
            var o = n.Origin;
            var p = o.Red<XS.ParameterSyntax>();
            var attributes = o.AttributesNode(p.AttributeLists);
            var mods = o.Token(p.AsKeyword) != null ? o.Node(p.AsKeyword) : null;
            bool hasParamArrayAttribute = false;
            var attributeList = getAttributes(attributes);
            if (hasAttribute(attributeList, "ParamArray"))
            {
                hasParamArrayAttribute = true;
                removeAttribute(attributes, "ParamArray");
                attributeList = getAttributes(attributes);
                // any AS, IS, REF or OUT becomes PARAMS, CONST stays
                mods.MarkParams();
                PutParameterModifiers(mods, ParameterModifierTokens(mods));
            }

            var id = o.Token(p.Identifier);
            if (id.Type == XP.ELLIPSIS)
            {
                n.Put(_syntaxFactory.Parameter(
                    attributeLists: default,
                    modifiers: default,
                    type: null,
                    identifier: id.SyntaxLiteralValue(_options), null));
                return;
            }
            TypeSyntax type = _getParameterType(mods != null ? o.Node(p.Type) : null, n);
            type.XCanBeVoStruct = true;
            if (mods != null)
            {
                foreach (var token in ParameterModifierTokens(mods))
                {
                    if (token.Type == XP.IS)
                    {
                        type.XVoIsDecl = true;
                        break;
                    }
                }
            }

            var def = o.Token(p.AssignToken) != null ? o.Node(p.DefaultValue) : null;
            var par = _syntaxFactory.Parameter(
                attributeLists: attributeList,
                modifiers: mods?.GetList<SyntaxToken>() ?? default,
                type: type,
                identifier: o.Node(p.Identifier).Get<SyntaxToken>(),
                @default: def == null ? null : _syntaxFactory.EqualsValueClause(
                    SyntaxFactory.EqualsToken,
                    def.Get<ExpressionSyntax>()));

            if (hasParamArrayAttribute)
            {
                par = par.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_ExplicitParamArrayOrCollection));
            }
            n.Put(par);
        }

        private void LowerTypeparameters(XsNode n)
        {
            var o = n.Origin;
            var parameters = _pool.AllocateSeparated<TypeParameterSyntax>();
            foreach (var tp in o.Red<XS.TypeParameterListSyntax>().Parameters)
            {
                if (parameters.Count > 0)
                    parameters.AddSeparator(SyntaxFactory.CommaToken);
                parameters.Add(o.Node(tp).Get<TypeParameterSyntax>());
            }
            n.Put(_syntaxFactory.TypeParameterList(SyntaxFactory.MakeToken(SyntaxKind.LessThanToken),
                parameters,
                SyntaxFactory.MakeToken(SyntaxKind.GreaterThanToken)));
            _pool.Free(parameters);
        }

        private void LowerTypeparameter(XsNode n)
        {
            var o = n.Origin;
            var tp = o.Red<XS.TypeParameterSyntax>();
            n.Put(_syntaxFactory.TypeParameter(
                attributeLists: getAttributes(o.AttributesNode(tp.AttributeLists)),
                varianceKeyword: o.Token(tp.VarianceKeyword)?.SyntaxKeyword(),
                identifier: o.Node(tp.Identifier).Get<SyntaxToken>()));
        }

        private void LowerConstraintsClause(XsNode n)
        {
            var o = n.Origin;
            var clause = o.Red<XS.TypeParameterConstraintClauseSyntax>();
            var constraints = _pool.AllocateSeparated<TypeParameterConstraintSyntax>();
            foreach (var c in clause.Constraints)
            {
                if (constraints.Count > 0)
                    constraints.AddSeparator(SyntaxFactory.CommaToken);
                constraints.Add(o.Node(c).Get<TypeParameterConstraintSyntax>());
            }
            n.Put(_syntaxFactory.TypeParameterConstraintClause(
                SyntaxFactory.MakeToken(SyntaxKind.WhereKeyword),
                o.Node(clause.Name).Get<IdentifierNameSyntax>(),
                SyntaxFactory.ColonToken,
                constraints));
            _pool.Free(constraints);
        }

        private void LowerTypeConstraint(XsNode n)
        {
            var o = n.Origin;
            var t = o.Red<XS.TypeConstraintSyntax>();
            n.Put(_syntaxFactory.TypeConstraint(o.NodeOpt(t.Type)?.Get<TypeSyntax>() ?? MissingType()));
        }

        private void LowerClassOrStructConstraint(XsNode n)
        {
            var o = n.Origin;
            var key = o.Token(o.Red<XS.ClassOrStructConstraintSyntax>().Keyword);
            n.Put(_syntaxFactory.ClassOrStructConstraint(
                key.ConstraintKind(),
                key.SyntaxKeyword(),
                questionToken: null));
        }

        #endregion

        #region Functions, procedures and local functions

        /// <summary>The modifier tokens of a declaration node (a slot without a node of its own).</summary>
        protected static List<IToken> ModifierTokens(XsOrigin o)
        {
            var node = o.Red<Microsoft.CodeAnalysis.SyntaxNode>();
            var modifiers = node switch
            {
                XS.FunctionDeclarationSyntax f => f.Modifiers,
                XS.LocalFunctionStatementSyntax lf => lf.Modifiers,
                XS.MethodDeclarationSyntax m => m.Modifiers,
                XS.ConstructorDeclarationSyntax c => c.Modifiers,
                XS.DestructorDeclarationSyntax d => d.Modifiers,
                XS.TypeDeclarationSyntax t => t.Modifiers,
                XS.DelegateDeclarationSyntax dd => dd.Modifiers,
                XS.EnumDeclarationSyntax e => e.Modifiers,
                XS.FieldDeclarationSyntax fd => fd.Modifiers,
                XS.OperatorDeclarationSyntax od => od.Modifiers,
                XS.EventDeclarationSyntax ev => ev.Modifiers,
                XS.PropertyDeclarationSyntax pd => pd.Modifiers,
                XS.AccessorDeclarationSyntax a => a.Modifiers,
                XS.DefineDeclarationSyntax de => de.Modifiers,
                XS.GlobalDeclarationSyntax g => g.Modifiers,
                XS.DllDeclarationSyntax dll => dll.Modifiers,
                XS.VoStructDeclarationSyntax vs => vs.Modifiers,
                XS.FoxClassVarsSyntax fv => fv.Modifiers,
                XS.FoxFieldSyntax ff => ff.Modifiers,
                XS.FoxAddObjectSyntax fa => fa.Modifiers,
                XS.FoxDllDeclarationSyntax fd => fd.Modifiers,
                XS.FoxClassDeclarationSyntax fc => fc.Modifiers,
                XS.FoxMethodSyntax fm => fm.Modifiers,
                XS.XppClassDeclarationSyntax xc => xc.Modifiers,
                XS.XppClassVarsSyntax xv => xv.Modifiers,
                XS.XppMethodDeclarationSyntax xd => xd.Modifiers,
                XS.XppPropertyDeclarationSyntax xp => xp.Modifiers,
                XS.XppInlineMethodSyntax xi => xi.Modifiers,
                XS.XppMethodSyntax xm => xm.Modifiers,
                _ => throw new InvalidOperationException("no modifiers in " + node.GetType().Name),
            };
            var tokens = new List<IToken>(modifiers.Count);
            foreach (var m in modifiers)
            {
                tokens.Add(o.Token(m));
            }
            return tokens;
        }

        /// <summary>The signature parts of a declaration node (<see cref="XsSignature"/>) as the side objects of the contexts the bridge built for them.</summary>
        protected static MemberParts WithSignature(MemberParts parts, XsOrigin o)
        {
            var s = XsSignature.Of(o.Red<Microsoft.CodeAnalysis.SyntaxNode>());
            parts.Id = o.Node(s.Identifier);
            parts.Name = o.Token(s.Identifier).Text;
            parts.TypeParameters = o.NodeOpt(s.TypeParameters);
            parts.ParamList = o.NodeOpt(s.Parameters);
            parts.ParamCount = s.Parameters?.Parameters.Count ?? 0;
            if (o.Token(s.AsKeyword) != null)
            {
                parts.ReturnType = o.Node(s.ReturnType);
                parts.ReturnTypeText = TokenText(o, s.ReturnType);
            }
            var constraints = new List<XsNode>(s.Constraints.Count);
            foreach (var c in s.Constraints)
            {
                constraints.Add(o.Node(c));
            }
            parts.Constraints = constraints;
            parts.CC = CallingConvention(o);
            parts.ExpressionBody = s.ExpressionBody != null ? o.Node(s.ExpressionBody.Expression) : null;
            return parts;
        }

        /// <summary>The side object of the <c>callingconvention</c> of a declaration node, null without a calling convention.</summary>
        protected static XsNode CallingConvention(XsOrigin o)
        {
            var cc = XsSignature.Of(o.Red<Microsoft.CodeAnalysis.SyntaxNode>()).CallingConvention;
            return o.Token(cc) != null ? o.Node(cc) : null;
        }

        /// <summary>The calling convention token of a declaration node (the origin of its <c>callingconvention</c>).</summary>
        protected static IToken CallingConventionToken(XsOrigin o)
            => o.Token(XsSignature.Of(o.Red<Microsoft.CodeAnalysis.SyntaxNode>()).CallingConvention);

        /// <summary>
        /// The parameter contexts (null without a parameter list), the calling convention and the return type of a declaration
        /// node, as the RT dialects decide the CLIPPER calling convention from them.
        /// </summary>
        protected static (IList<XP.ParameterContext> Parameters, IToken Convention, XP.DatatypeContext ReturnType) ClipperInputs(XsOrigin o)
        {
            var s = XsSignature.Of(o.Red<Microsoft.CodeAnalysis.SyntaxNode>());
            List<XP.ParameterContext> parameters = null;
            if (s.Parameters != null)
            {
                parameters = new List<XP.ParameterContext>(s.Parameters.Parameters.Count);
                foreach (var p in s.Parameters.Parameters)
                {
                    parameters.Add(o.Context<XP.ParameterContext>(p));
                }
            }
            var returnType = o.Token(s.AsKeyword) != null ? o.Context<XP.DatatypeContext>(s.ReturnType) : null;
            return (parameters, o.Token(s.CallingConvention), returnType);
        }

        /// <summary>
        /// The number of statements of a member's body: the statements' side objects of a lowered block
        /// (<see cref="BlockStatements(XsOrigin)"/>); a constructor's block, which the bridge builds after its chain without
        /// registering the statements, counts the body's statements after the first <paramref name="skip"/>, without the empty
        /// UDC statements the bridge folds into the end of statement before them.
        /// </summary>
        internal static int StatementCount(XsOrigin o, XS.StatementBlockSyntax body, int skip = 0)
        {
            var block = o.Node(body);
            if (block.IsLinkTarget)
            {
                return BlockStatements(block.Origin).Count;
            }
            int count = 0;
            int i = 0;
            foreach (var s in body.Statements)
            {
                if (i++ < skip || s is XS.UdcStatementSyntax { Tokens.Count: 0 })
                {
                    continue;
                }
                count++;
            }
            return count;
        }

        private void LowerFuncprocModifiers(XsNode n)
        {
            // EXTERN (set in EnterVodll) and IsStaticVisible are transformation state on the context
            PutFuncprocModifiers((XP.FuncprocModifiersContext)n.Context, ModifierTokens(n.Origin));
        }

        private void LowerEnterFuncproc(XsNode n)
        {
            var o = n.Origin;
            var f = o.Red<XS.FunctionDeclarationSyntax>();
            // the member data and the entity are transformation state on the context
            SetFuncprocData((XP.FuncprocContext)n.Context, o.Token(f.Keyword), o.Token(f.Identifier).Text,
                o.Token(f.AsKeyword) != null ? o.Node(f.ReturnType) : null);
        }

        private void LowerFuncproc(XsNode n)
        {
            var o = n.Origin;
            var f = o.Red<XS.FunctionDeclarationSyntax>();
            var parts = new MemberParts
            {
                Keyword = o.Token(f.Keyword),
                // VO style after the signature, else XPP style before FUNCTION / PROCEDURE
                InitExit = o.Token(f.InitExitClause) ?? o.Token(f.InitExitPrefix),
                Attributes = o.AttributesNode(f.AttributeLists),
                Modifiers = f.Modifiers.Count > 0 ? o.OwnNode(XsRole.Modifiers) : null,
                End = o.Node(f.Eos),
                StmtBlk = o.Node(f.Body),
                StatementCount = StatementCount(o, f.Body),
            };
            // the entity's member data and body are transformation state on the context
            PutFuncproc((XP.FuncprocContext)n.Context, WithSignature(parts, o));
        }

        private static IToken LocalfuncprocKeyword(XsOrigin o) => o.Token(o.Red<XS.LocalFunctionStatementSyntax>().Keyword);

        private void LowerLocalfuncproc(XsNode n)
        {
            var o = n.Origin;
            var lf = o.Red<XS.LocalFunctionStatementSyntax>();
            var parts = new MemberParts
            {
                Keyword = o.Token(lf.Keyword),
                Modifiers = lf.Modifiers.Count > 0 ? o.OwnNode(XsRole.Modifiers) : null,
                End = o.Node(lf.Eos),
                StmtBlk = o.Node(lf.Body),
                StatementCount = StatementCount(o, lf.Body),
            };
            // the entity's member data and body are transformation state on the context
            PutLocalfuncproc((XP.LocalfuncprocContext)n.Context, WithSignature(parts, o));
        }

        private void LowerLocalFunctionStmt(XsNode n)
        {
            n.Put(n.Origin.OwnNode(XsRole.Declaration).Get<StatementSyntax>());
        }

        #endregion

        #region Methods, constructors and destructors

        /// <summary>The <c>CLASS</c> clause of a method, constructor or destructor outside its class, as the bridge built it.</summary>
        private static void WithClassClause(MemberParts parts, XsOrigin o, RedToken className)
        {
            var name = o.Token(className);
            if (name != null)
            {
                parts.ClassId = o.Node(className);
                parts.ClassName = name.Text;
            }
        }

        private void LowerMemberModifiers(XsNode n)
        {
            var o = n.Origin;
            // the modifiers of a method, an event or a property; only a method can be generic
            var m = o.Red<Microsoft.CodeAnalysis.SyntaxNode>() as XS.MethodDeclarationSyntax;
            PutMemberModifiers(n, ModifierTokens(o), m != null && (m.TypeParameterList != null || m.ConstraintClauses.Count > 0),
                IsInType(n, XsSyntaxKind.InterfaceDeclaration), IsInType(n, XsSyntaxKind.StructureDeclaration));
        }

        /// <summary>The name of a method node.</summary>
        protected static string MethodName(XsOrigin o) => o.Token(o.Red<XS.MethodDeclarationSyntax>().Identifier).Text;

        private static void LowerEnterMethod(XsNode n)
        {
            var o = n.Origin;
            var m = o.Red<XS.MethodDeclarationSyntax>();
            // the member data is transformation state on the context
            SetMethodData((XP.MethodContext)n.Context, o.Token(m.Keyword).Type, m.Modifiers.Count > 0 ? ModifierTokens(o) : null);
        }

        /// <summary>The parts of a method node (<see cref="MemberParts"/>), also read by the RT dialects.</summary>
        protected static MemberParts MethodParts(XsOrigin o)
        {
            var m = o.Red<XS.MethodDeclarationSyntax>();
            var parts = new MemberParts
            {
                Keyword = o.Token(m.Keyword),
                Attributes = o.AttributesNode(m.AttributeLists),
                ExplicitIface = m.ExplicitInterface != null ? o.Node(m.ExplicitInterface) : null,
                End = o.Node(m.Eos),
                StmtBlk = o.Node(m.Body),
                StatementCount = StatementCount(o, m.Body),
            };
            if (m.Modifiers.Count > 0)
            {
                parts.Modifiers = o.OwnNode(XsRole.Modifiers);
                parts.ModifierTokens = ModifierTokens(o);
            }
            WithClassClause(parts, o, m.ClassName);
            if (m.ParameterList?.Parameters.Count > 0)
            {
                var p = m.ParameterList.Parameters[0];
                var first = o.Node(p);
                parts.FirstParam = first;
                parts.FirstParamSelf = o.Token(p.SelfKeyword);
                // the SELF of [Extension], set in EnterParameter
                parts.FirstParamExtensionSelf = first.ExtensionSelf;
                // the parameter's modifiers (with an AS clause) get SELF from the parameter or from [Extension]
                parts.FirstParamSelfModifier = o.Token(p.AsKeyword) != null && (parts.FirstParamSelf ?? parts.FirstParamExtensionSelf) != null;
            }
            return WithSignature(parts, o);
        }

        private void LowerMethod(XsNode n)
        {
            // the entity's member data, class nesting and body are transformation state on the context
            PutMethod((XP.MethodContext)n.Context, MethodParts(n.Origin));
        }

        /// <summary>
        /// Is the first statement of a constructor's body its chain call (<c>SUPER(...)</c> / <c>SELF(...)</c>)? The condition the
        /// bridge builds a <c>constructorchain</c> on (ContextBridge.Constructor), the ANTLR type test of the statement's context.
        /// </summary>
        internal static bool IsConstructorChain(XsOrigin o, XS.StatementBlockSyntax body)
        {
            if (body.Statements.Count == 0 || body.Statements[0] is not XS.ExpressionStatementSyntax es || es.Expressions.Count != 1 ||
                es.Expressions[0] is not XS.InvocationExpressionSyntax inv || inv.Expression is not XS.NameExpressionSyntax callee)
            {
                return false;
            }
            var type = o.Token(callee.Identifier)?.Type;
            return type == XSharpLexer.SELF || type == XSharpLexer.SUPER;
        }

        /// <summary>The parts of a constructor node (<see cref="MemberParts"/>), also read by the RT dialects.</summary>
        protected static MemberParts ConstructorParts(XsOrigin o)
        {
            var c = o.Red<XS.ConstructorDeclarationSyntax>();
            var parts = new MemberParts
            {
                Keyword = o.Token(c.ConstructorKeyword),
                Attributes = o.AttributesNode(c.AttributeLists),
                Modifiers = c.Modifiers.Count > 0 ? o.OwnNode(XsRole.Modifiers) : null,
                ParamList = o.NodeOpt(c.ParameterList),
                CC = CallingConvention(o),
                ExpressionBody = c.ExpressionBody != null ? o.Node(c.ExpressionBody.Expression) : null,
                End = o.Node(c.Eos),
                StmtBlk = o.Node(c.Body),
            };
            WithClassClause(parts, o, c.ClassName);
            // a chain call (SUPER(...) / SELF(...)) is the first statement of the body
            int skip = 0;
            if (IsConstructorChain(o, c.Body))
            {
                var chain = o.Node(c.Body.Statements[0]);
                parts.Chain = chain;
                parts.ChainArgList = chain.ChainArguments;
                skip = 1;
            }
            parts.StatementCount = StatementCount(o, c.Body, skip);
            return parts;
        }

        private void LowerConstructor(XsNode n)
        {
            // the entity's member data, class nesting and body are transformation state on the context
            PutConstructor((XP.ConstructorContext)n.Context, ConstructorParts(n.Origin));
        }

        /// <summary>The parts of a destructor node (<see cref="MemberParts"/>), also read by the RT dialects.</summary>
        protected static MemberParts DestructorParts(XsOrigin o)
        {
            var d = o.Red<XS.DestructorDeclarationSyntax>();
            var parts = new MemberParts
            {
                Keyword = o.Token(d.DestructorKeyword),
                Attributes = o.AttributesNode(d.AttributeLists),
                Modifiers = d.Modifiers.Count > 0 ? o.OwnNode(XsRole.Modifiers) : null,
                ExpressionBody = d.ExpressionBody != null ? o.Node(d.ExpressionBody.Expression) : null,
                End = o.Node(d.Eos),
                StmtBlk = o.Node(d.Body),
                StatementCount = StatementCount(o, d.Body),
            };
            WithClassClause(parts, o, d.ClassName);
            return parts;
        }

        private void LowerDestructor(XsNode n)
        {
            // the entity's member data, class nesting and body are transformation state on the context
            PutDestructor((XP.DestructorContext)n.Context, DestructorParts(n.Origin));
        }

        /// <summary>A method, constructor, destructor or operator in a class: the member's declaration, its sequence point ending at its first line.</summary>
        private static void LowerMemberWrapper(XsNode n)
        {
            var o = n.Origin;
            var eos = o.Red<Microsoft.CodeAnalysis.SyntaxNode>() switch
            {
                XS.MethodDeclarationSyntax m => m.Eos,
                XS.ConstructorDeclarationSyntax c => c.Eos,
                XS.DestructorDeclarationSyntax d => d.Eos,
                XS.OperatorDeclarationSyntax op => op.Eos,
                var node => throw new InvalidOperationException("no member wrapper for " + node.GetType().Name),
            };
            n.SetSequencePoint(o.Node(eos));
            n.Put(o.OwnNode(XsRole.Node).Get<MemberDeclarationSyntax>());
        }

        #endregion

        #region Types, namespaces and usings

        /// <summary>A type or an event nested in a class: its declaration.</summary>
        private static void LowerNestedType(XsNode n)
        {
            n.Put(n.Origin.OwnNode(XsRole.Node).Get<MemberDeclarationSyntax>());
        }

        private static List<XsNode> Datatypes(XsOrigin o, IEnumerable<XS.TypeSyntax> types)
        {
            var list = new List<XsNode>();
            foreach (var t in types)
            {
                list.Add(o.Node(t));
            }
            return list;
        }

        private static List<XsNode> Constraints(XsOrigin o, IEnumerable<XS.TypeParameterConstraintClauseSyntax> clauses)
        {
            var list = new List<XsNode>();
            foreach (var c in clauses)
            {
                list.Add(o.Node(c));
            }
            return list;
        }

        /// <summary>The side objects of the <c>classmember</c> contexts of a type's members (<see cref="XsRole.Member"/>).</summary>
        private static List<XsNode> ClassMembers(XsOrigin o, IEnumerable<XS.MemberDeclarationSyntax> members)
        {
            var list = new List<XsNode>();
            foreach (var m in members)
            {
                list.Add(o.Node(m, XsRole.Member));
            }
            return list;
        }

        /// <summary>The side object of the <c>classModifiers</c> of a type, delegate or enum node, null without modifiers.</summary>
        private static XsNode TypeModifiers(XsOrigin o, int count)
            => count > 0 ? o.OwnNode(XsRole.Modifiers) : null;

        /// <summary>The parts of a class, structure or interface node (<see cref="TypeParts"/>), without the keyword and the base types.</summary>
        private static TypeParts TypeDeclParts(XsOrigin o)
        {
            var t = o.Red<XS.TypeDeclarationSyntax>();
            return new TypeParts
            {
                HeaderEnd = o.Node(t.Eos).Stop,
                IsRecord = o.Token(t.RecordKeyword) != null,
                Attributes = o.AttributesNode(t.AttributeLists),
                Modifiers = TypeModifiers(o, t.Modifiers.Count),
                Namespace = o.NodeOpt(t.NamePrefix),
                Id = o.Node(t.Identifier),
                TypeParameters = o.NodeOpt(t.TypeParameterList),
                ParamList = o.NodeOpt(t.ParameterList),
                Constraints = Constraints(o, t.ConstraintClauses),
                Members = ClassMembers(o, t.Members),
            };
        }

        private void LowerClass(XsNode n)
        {
            var o = n.Origin;
            var t = o.Red<XS.TypeDeclarationSyntax>();
            var parts = TypeDeclParts(o);
            parts.Keyword = o.Token(t.RecordKeyword) ?? o.Token(t.Keyword);
            if (o.Token(t.InheritKeyword) != null)
            {
                parts.BaseType = o.Node(t.BaseTypes[0]);
            }
            if (o.Token(t.ImplementsKeyword) != null)
            {
                parts.Interfaces = Datatypes(o, t.Interfaces);
            }
            // the class entity and its members are transformation state on the context
            PutClass((XP.Class_Context)n.Context, parts);
        }

        private void LowerStructure(XsNode n)
        {
            var o = n.Origin;
            var t = o.Red<XS.TypeDeclarationSyntax>();
            var parts = TypeDeclParts(o);
            parts.Keyword = o.Token(t.Keyword);
            if (o.Token(t.ImplementsKeyword) != null)
            {
                parts.Interfaces = Datatypes(o, t.Interfaces);
            }
            // the class entity and its members are transformation state on the context
            PutStructure((XP.Structure_Context)n.Context, parts);
        }

        private void LowerInterface(XsNode n)
        {
            var o = n.Origin;
            var t = o.Red<XS.TypeDeclarationSyntax>();
            var parts = TypeDeclParts(o);
            parts.Keyword = o.Token(t.Keyword);
            // INHERIT (or COLON) with base types, else IMPLEMENTS with interfaces
            if (o.Token(t.InheritKeyword) != null)
            {
                parts.Interfaces = Datatypes(o, t.BaseTypes);
            }
            else if (o.Token(t.ImplementsKeyword) != null)
            {
                parts.Interfaces = Datatypes(o, t.Interfaces);
            }
            // the class entity and its members are transformation state on the context
            PutInterface((XP.Interface_Context)n.Context, parts);
        }

        private void LowerDelegate(XsNode n)
        {
            var o = n.Origin;
            var d = o.Red<XS.DelegateDeclarationSyntax>();
            // the entity's member data is transformation state on the context
            PutDelegate((XP.Delegate_Context)n.Context, new TypeParts
            {
                Keyword = o.Token(d.DelegateKeyword),
                HeaderEnd = o.Token(d.Eos),
                Attributes = o.AttributesNode(d.AttributeLists),
                Modifiers = TypeModifiers(o, d.Modifiers.Count),
                Namespace = o.NodeOpt(d.NamePrefix),
                Id = o.Node(d.Identifier),
                TypeParameters = o.NodeOpt(d.TypeParameterList),
                ParamList = o.NodeOpt(d.ParameterList),
                ReturnType = o.Token(d.AsKeyword) != null ? o.Node(d.ReturnType) : null,
                Constraints = Constraints(o, d.ConstraintClauses),
            });
        }

        private void LowerEnum(XsNode n)
        {
            var o = n.Origin;
            var e = o.Red<XS.EnumDeclarationSyntax>();
            var members = new List<XsNode>(e.Members.Count);
            foreach (var m in e.Members)
            {
                members.Add(o.Node(m));
            }
            PutEnum(n, new TypeParts
            {
                Keyword = o.Token(e.EnumKeyword),
                HeaderEnd = o.Node(e.Eos).Stop,
                Attributes = o.AttributesNode(e.AttributeLists),
                Modifiers = TypeModifiers(o, e.Modifiers.Count),
                Namespace = o.NodeOpt(e.NamePrefix),
                Id = o.Node(e.Identifier),
                BaseType = o.Token(e.BaseKeyword) != null ? o.Node(e.BaseType) : null,
                EnumMembers = members,
            });
        }

        private void LowerEnummember(XsNode n)
        {
            var o = n.Origin;
            var m = o.Red<XS.EnumMemberDeclarationSyntax>();
            PutEnummember(n, o.AttributesNode(m.AttributeLists), o.Node(m.Identifier),
                o.Token(m.AssignToken) != null ? o.Node(m.Value) : null);
        }

        private void LowerUsing(XsNode n)
        {
            var o = n.Origin;
            var u = o.Red<XS.UsingDirectiveSyntax>();
            PutUsing(n, o.Token(u.GlobalKeyword), o.Token(u.StaticKeyword), o.Token(u.UnsafeKeyword),
                o.NodeOpt(u.Alias), o.Node(u.Name));
        }

        /// <summary>A namespace: its entities are the side objects of the <c>entity</c> contexts of its members (<see cref="XsRole.Member"/>).</summary>
        private void LowerNamespace(XsNode n)
        {
            var (name, entities) = NamespaceParts(n.Origin);
            _exitNamespace(n, name, entities, IsFileScopedNamespace(n.Origin), NamespaceFullName(n, name));
        }

        /// <summary>The name and the side objects (carriers) of the <c>entity</c> contexts of a namespace node (<see cref="XsRole.Member"/>).</summary>
        internal static (string Name, List<XsNode> Entities) NamespaceParts(XsOrigin o)
        {
            var n = o.Red<XS.NamespaceDeclarationSyntax>();
            var entities = new List<XsNode>(n.Members.Count);
            foreach (var m in n.Members)
            {
                entities.Add(o.Node(m, XsRole.Member));
            }
            return (TokenText(o, n.Name), entities);
        }

        /// <summary>A namespace node without BEGIN: a file scoped namespace.</summary>
        internal static bool IsFileScopedNamespace(XsOrigin o) => o.Token(o.Red<XS.NamespaceDeclarationSyntax>().BeginKeyword) == null;

        /// <summary>The name of a namespace node with the names of the namespaces around it (<see cref="XsNode.EnclosingNamespace"/>).</summary>
        internal static string NamespaceFullName(XsNode ns, string name)
        {
            var fullName = name;
            for (var outer = ns.EnclosingNamespace; outer != null; outer = outer.EnclosingNamespace)
            {
                var oo = outer.Origin;
                fullName = TokenText(oo, oo.Red<XS.NamespaceDeclarationSyntax>().Name) + "." + fullName;
            }
            return fullName;
        }

        /// <summary>
        /// Is the side object of an <c>entity</c> an XBase++ METHOD implementation (the ANTLR test: the entity's child is an
        /// <c>XppmethodContext</c>)? The entity's carrier is registered by its member's node.
        /// </summary>
        internal static bool IsXppMethodEntity(XsNode entity) => entity.Kind == XsSyntaxKind.XppMethod;

        #endregion

        #region Fields, events and operators

        /// <summary>A class variable declaration in a class: its fields are added to the class, the declaration itself has a result only after an error.</summary>
        private static void LowerClsvars(XsNode n)
        {
            var member = n.Origin.OwnNode(XsRole.Node);
            if (member.CsNode != null)
                n.Put(member.Get<MemberDeclarationSyntax>());
        }

        private void LowerClassvars(XsNode n)
        {
            var o = n.Origin;
            var f = o.Red<XS.FieldDeclarationSyntax>();
            var tokens = ModifierTokens(o);
            PutClassvars(n, o.AttributesNode(f.AttributeLists), o.OwnNode(XsRole.Modifiers),
                tokens, tokens.Any(t => t.Type == XP.FIXED), Classvars(o));
        }

        /// <summary>
        /// The side objects of the <c>classvar</c> contexts of a field declaration's declarators. A <c>classvar</c> is lowered from
        /// its context (<see cref="VisitClassvar"/>): the type propagated from the next declarator is written to the context.
        /// </summary>
        private static List<XsNode> Classvars(XsOrigin o)
        {
            var f = o.Red<XS.FieldDeclarationSyntax>();
            var vars = new List<XsNode>(f.Declarators.Count);
            foreach (var d in f.Declarators)
            {
                vars.Add(o.Node(d));
            }
            return vars;
        }

        /// <summary>The modifier tokens of an event node, null without modifiers.</summary>
        private static List<IToken> EventModifierTokens(XsOrigin o)
            => o.Red<XS.EventDeclarationSyntax>().Modifiers.Count > 0 ? ModifierTokens(o) : null;

        private void LowerEvent(XsNode n)
        {
            var o = n.Origin;
            var e = o.Red<XS.EventDeclarationSyntax>();
            var parts = new EventParts
            {
                Keyword = o.Token(e.EventKeyword),
                Attributes = o.AttributesNode(e.AttributeLists),
                Modifiers = e.Modifiers.Count > 0 ? o.OwnNode(XsRole.Modifiers) : null,
                ExplicitIface = e.ExplicitInterface != null ? o.Node(e.ExplicitInterface) : null,
                Id = o.Node(e.Identifier),
            };
            if (e.Accessors.Count > 0)
            {
                // ADD and REMOVE blocks after the first line
                parts.Multi = o.Node(e.Eos);
                var accessors = new List<XsNode>(e.Accessors.Count);
                foreach (var a in e.Accessors)
                {
                    accessors.Add(o.Node(a));
                }
                parts.Accessors = accessors;
            }
            else
            {
                parts.End = o.Token(e.Eos);
                var accessors = new List<XsNode>(e.LineAccessors.Count);
                foreach (var a in e.LineAccessors)
                {
                    accessors.Add(o.Node(a));
                }
                parts.LineAccessors = accessors;
            }
            // the class nesting is transformation state on the context
            PutEvent((XP.Event_Context)n.Context, parts);
        }

        /// <summary>
        /// The parts of a single line or AUTO accessor node (<see cref="AccessorParts"/>): the expression of a property's GET,
        /// the expression list of the other keys.
        /// </summary>
        private static AccessorParts LineAccessorParts(XsOrigin o)
        {
            var a = o.Red<XS.AccessorDeclarationSyntax>();
            var parts = new AccessorParts
            {
                Key = o.Token(a.Keyword),
                Attributes = o.AttributesNode(a.AttributeLists),
                Modifiers = a.Modifiers.Count > 0 ? o.OwnNode(XsRole.Modifiers) : null,
            };
            if (a.Expressions.Count > 0)
            {
                if (IsGetKey(parts.Key))
                    parts.Expr = o.Node(a.Expressions[0]!);
                else
                    parts.ExprList = o.OwnNode(XsRole.ExpressionList);
            }
            return parts;
        }

        /// <summary>GET or the UDC separator of a single line GET accessor: its accessor has one expression.</summary>
        private static bool IsGetKey(IToken key) => key.Type == XSharpLexer.GET || key.Type == XSharpLexer.UDCSEP;

        /// <summary>The parts of a multi line accessor node (<see cref="AccessorParts"/>): a body or an expression body.</summary>
        private static AccessorParts BlockAccessorParts(XsOrigin o)
        {
            var a = o.Red<XS.AccessorDeclarationSyntax>();
            return new AccessorParts
            {
                Key = o.Token(a.Keyword),
                Attributes = o.AttributesNode(a.AttributeLists),
                Modifiers = a.Modifiers.Count > 0 ? o.OwnNode(XsRole.Modifiers) : null,
                ExpressionBody = a.ExpressionBody != null ? o.Node(a.ExpressionBody.Expression) : null,
                StmtBlk = a.Body != null ? o.Node(a.Body) : null,
            };
        }

        private void LowerOperator(XsNode n)
        {
            var o = n.Origin;
            var op = o.Red<XS.OperatorDeclarationSyntax>();
            var parts = new OperatorParts
            {
                End = o.Node(op.Eos),
                Attributes = o.AttributesNode(op.AttributeLists),
                Modifiers = op.Modifiers.Count > 0 ? o.OwnNode(XsRole.Modifiers) : null,
                ParamList = o.Node(op.ParameterList),
                ParamCount = op.ParameterList.Parameters.Count,
                ExpressionBody = op.ExpressionBody != null ? o.Node(op.ExpressionBody.Expression) : null,
                StmtBlk = o.Node(op.Body),
            };
            int kind = o.Token(op.OperatorToken).Type;
            if (kind == XSharpLexer.IMPLICIT || kind == XSharpLexer.EXPLICIT)
            {
                parts.Conversion = o.Node(op.OperatorToken);
            }
            else
            {
                parts.Operation = o.Node(op.OperatorToken);
                parts.OperationToken = o.Token(op.OperatorToken);
            }
            // >> is one token of the new tree (its second '>' the next stream token) or two
            parts.Gt = (XsSyntaxKind)op.OperatorToken.RawKind == XsSyntaxKind.RSHIFT ? o.SecondToken(op.OperatorToken) : o.Token(op.SecondGreaterThanToken);
            // the entity's member data and body are transformation state on the context
            PutOperator((XP.Operator_Context)n.Context, parts);
        }

        #endregion

        #region Properties

        /// <summary>The modifier tokens of a property node, null without modifiers.</summary>
        private static List<IToken> PropertyModifierTokens(XsOrigin o)
            => o.Red<XS.PropertyDeclarationSyntax>().Modifiers.Count > 0 ? ModifierTokens(o) : null;

        /// <summary>The end of statement of a single line or AUTO property node; null for a multi line property.</summary>
        private static IToken PropertyEnd(XsOrigin o)
        {
            var p = o.Red<XS.PropertyDeclarationSyntax>();
            return o.Token(p.AutoKeyword) != null || p.LineAccessors.Count > 0 ? o.Token(p.Eos) : null;
        }

        private void LowerProperty(XsNode n)
        {
            var o = n.Origin;
            var p = o.Red<XS.PropertyDeclarationSyntax>();
            var parts = new PropertyParts
            {
                Keyword = o.Token(p.PropertyKeyword),
                Attributes = o.AttributesNode(p.AttributeLists),
                Modifiers = p.Modifiers.Count > 0 ? o.OwnNode(XsRole.Modifiers) : null,
                ExplicitIface = p.ExplicitInterface != null ? o.Node(p.ExplicitInterface) : null,
                ParamList = o.NodeOpt(p.ParameterList),
                ParamCount = p.ParameterList?.Parameters.Count ?? 0,
                Type = o.NodeOpt(p.Type),
                Auto = o.Token(p.AutoKeyword),
                End = PropertyEnd(o),
            };
            var id = o.Token(p.Identifier);
            if (id.Type == XSharpLexer.SELF)
                parts.Self = id;
            else
                parts.Id = o.Node(p.Identifier);
            if (parts.Auto != null)
            {
                var accessors = new List<XsNode>(p.LineAccessors.Count);
                foreach (var a in p.LineAccessors)
                {
                    accessors.Add(o.Node(a));
                }
                parts.AutoAccessors = accessors;
                parts.Initializer = o.NodeOpt(p.Initializer);
            }
            else if (p.LineAccessors.Count > 0)
            {
                var accessors = new List<XsNode>(p.LineAccessors.Count);
                foreach (var a in p.LineAccessors)
                {
                    accessors.Add(o.Node(a));
                }
                parts.LineAccessors = accessors;
                var first = p.LineAccessors[0]!;
                parts.SetOnly = p.LineAccessors.Count == 1 && o.Token(first.Keyword).Type == XSharpLexer.SET && first.Expressions.Count == 0;
            }
            else
            {
                // the accessors after the first line
                parts.Multi = o.Node(p.Eos);
                var accessors = new List<XsNode>(p.Accessors.Count);
                foreach (var a in p.Accessors)
                {
                    accessors.Add(o.Node(a));
                }
                parts.Accessors = accessors;
            }
            // the entity's member data and class nesting are transformation state on the context
            PutProperty((XP.PropertyContext)n.Context, parts);
        }

        /// <summary>The side objects of the <c>parameter</c> contexts of a property's parameter list node.</summary>
        private static List<XsNode> PropertyParameters(XsOrigin o)
        {
            var list = o.Red<XS.BaseParameterListSyntax>();
            var parameters = new List<XsNode>(list.Parameters.Count);
            foreach (var p in list.Parameters)
            {
                parameters.Add(o.Node(p));
            }
            return parameters;
        }

        /// <summary>
        /// Is the side object in a type of the kind (the ANTLR walks <c>isInInterface</c> and <c>isInStructure</c>: the type around
        /// the first enclosing <c>classmember</c>, the side object registered as a member, is an interface or a structure)?
        /// </summary>
        internal static bool IsInType(XsNode node, XsSyntaxKind typeKind)
        {
            for (var p = node.Parent; p != null; p = p.Parent)
            {
                if (p.Role == XsRole.Member)
                {
                    return p.Parent?.Kind == typeKind;
                }
            }
            return false;
        }

        /// <summary>
        /// A single line accessor of a property. An empty SET gets a body when the property is not EXTERN, ABSTRACT or in an
        /// interface and one of its first two line accessors is a GET with an expression.
        /// </summary>
        private void LowerPropertyLineAccessor(XsNode n)
        {
            var property = n.Parent;
            var po = property.Origin;
            var p = po.Red<XS.PropertyDeclarationSyntax>();
            var modifiers = PropertyModifierTokens(po) ?? new List<IToken>();
            var isExtern = modifiers.Any(t => t.Type == XSharpLexer.EXTERN);
            var isAbstract = modifiers.Any(t => t.Type == XSharpLexer.ABSTRACT);
            // the tokens of the property's accessors are read through the property's origin
            bool HasGetExpr(XS.AccessorDeclarationSyntax a) => IsGetKey(po.Token(a.Keyword)) && a.Expressions.Count > 0;
            var setNeedsBody = !isExtern && !isAbstract && !IsInType(property, XsSyntaxKind.InterfaceDeclaration) && p.LineAccessors.Count > 1 &&
                (HasGetExpr(p.LineAccessors[0]!) || HasGetExpr(p.LineAccessors[1]!));
            PutPropertyLineAccessor(n, LineAccessorParts(n.Origin), setNeedsBody);
        }

        /// <summary>The keyword of an accessor node.</summary>
        private static IToken AccessorKey(XsOrigin o) => o.Token(o.Red<XS.AccessorDeclarationSyntax>().Keyword);

        /// <summary>The parts of a multi line property accessor node: <see cref="BlockAccessorParts"/> and its last end of statement.</summary>
        private static AccessorParts PropertyAccessorParts(XsOrigin o)
        {
            var a = o.Red<XS.AccessorDeclarationSyntax>();
            var parts = BlockAccessorParts(o);
            if (a.End != null)
                parts.End = o.Node(a.End.Eos);
            else if (o.Token(a.Eos) != null)
                parts.End = o.Node(a.Eos);
            return parts;
        }

        /// <summary>A property in a class: the property's declaration, its sequence point ending at a single line property's end.</summary>
        private static void LowerClsproperty(XsNode n)
        {
            var o = n.Origin;
            n.SetSequencePoint(PropertyEnd(o));
            n.Put(o.OwnNode(XsRole.Node).Get<MemberDeclarationSyntax>());
        }

        #endregion

        #region DEFINE, GLOBAL and _DLL

        private void LowerVodefine(XsNode n)
        {
            var o = n.Origin;
            var d = o.Red<XS.DefineDeclarationSyntax>();
            PutVodefine(n, new DefineParts
            {
                D = o.Token(d.DefineKeyword),
                End = o.Token(d.Eos),
                Modifiers = d.Modifiers.Count > 0 ? o.OwnNode(XsRole.Modifiers) : null,
                Id = o.Node(d.Identifier),
                Expr = o.Node(d.Value),
                DataType = o.Token(d.AsKeyword) != null ? o.Node(d.Type) : null,
            });
        }

        /// <summary>
        /// The side objects of the <c>classvar</c> contexts of a global's declarators. A <c>classvar</c> is lowered from its context
        /// (<see cref="VisitClassvar"/>): the type propagated from the next declarator is written to the context.
        /// </summary>
        private static List<XsNode> GlobalVars(XsOrigin o)
        {
            var g = o.Red<XS.GlobalDeclarationSyntax>();
            var vars = new List<XsNode>(g.Declarators.Count);
            foreach (var v in g.Declarators)
            {
                vars.Add(o.Node(v));
            }
            return vars;
        }

        private void LowerVoglobal(XsNode n)
        {
            var o = n.Origin;
            var g = o.Red<XS.GlobalDeclarationSyntax>();
            // GLOBAL with its modifiers, or STATIC without GLOBAL (the modifier list is this STATIC)
            var isGlobal = o.Token(g.GlobalKeyword) != null;
            PutVoglobal(n, new GlobalParts
            {
                End = o.Token(g.Eos),
                Static = isGlobal ? null : o.Token(g.Modifiers[0]),
                Modifiers = isGlobal && g.Modifiers.Count > 0 ? o.OwnNode(XsRole.Modifiers) : null,
                Attributes = o.AttributesNode(g.AttributeLists),
                Vars = GlobalVars(o),
            });
        }

        /// <summary>The parts of a _DLL declaration node.</summary>
        internal static DllParts VodllParts(XsOrigin o)
        {
            var d = o.Red<XS.DllDeclarationSyntax>();
            var t = d.Target;
            var parts = new DllParts
            {
                Attributes = o.Attributes<XP.AttributesContext>(d.AttributeLists),
                Modifiers = d.Modifiers.Count > 0 ? o.Own<XP.FuncprocModifiersContext>(XsRole.Modifiers) : null,
                Keyword = o.Token(d.Keyword),
                Id = o.Context<XP.IdentifierContext>(d.Identifier),
                ParamList = o.ContextOpt<XP.ParameterListContext>(d.ParameterList),
                Type = o.Token(d.AsKeyword) != null ? o.Context<XP.DatatypeContext>(d.ReturnType) : null,
                Convention = o.Token(d.CallingConvention),
                Dll = o.Token(t.DllName),
                Extension = o.Token(t.Extension),
                Ordinal = o.Token(t.Ordinal),
                Entrypoint = o.Token(t.EntryPoint),
                Address = o.Token(t.AddressToken),
                Number = o.Token(t.Number),
                CharSet = o.Token(t.CharSet),
            };
            if (parts.Convention != null)
            {
                parts.CallingConvention = o.Context<XP.DllcallconvContext>(d.CallingConvention);
            }
            if (d.ParameterList != null)
            {
                parts.Parameters = new List<XP.ParameterContext>(d.ParameterList.Parameters.Count);
                foreach (var p in d.ParameterList.Parameters)
                {
                    parts.Parameters.Add(o.Context<XP.ParameterContext>(p));
                }
            }
            return parts;
        }

        #endregion

        #region Literals

        /// <summary>
        /// The value inside a literal or usual type name expression (<c>literalValue</c>, <c>parserLiteralValue</c>,
        /// <c>usualTypeName</c>): built from the node of the expression, which has no node of its own for it.
        /// </summary>
        private static T ValueContext<T>(XsOrigin o) where T : XSharpParserRuleContext => o.Own<T>(XsRole.Value);

        /// <summary>The token of a <c>literalValue</c>.</summary>
        internal static IToken LiteralToken(XsOrigin o) => o.Token(o.Red<XS.LiteralExpressionSyntax>().Token);

        /// <summary>The tokens of a <c>parserLiteralValue</c>, braces included.</summary>
        private static List<IToken> ParserLiteralTokens(XsOrigin o)
        {
            var tokens = new List<IToken>();
            foreach (var token in o.Red<XS.ParserLiteralExpressionSyntax>().Tokens)
            {
                tokens.Add(o.Token(token));
            }
            return tokens;
        }

        /// <summary>
        /// Whether a <c>parserLiteralValue</c> has hours: <c>'{' '^' Year '-' Month '-' Day Hours ...</c>, the integer after the day
        /// of the braced form (the form <c>Year . Month . Day</c> starts with the year).
        /// </summary>
        private static bool ParserLiteralHasHours(List<IToken> tokens)
            => tokens[0].Type != XP.INT_CONST && tokens.Count > 8 && tokens[7].Type == XP.INT_CONST;

        /// <summary>The type keyword of a <c>usualTypeName</c>: the only token of its node.</summary>
        private static IToken UsualTypeNameToken(XsOrigin o) => o.Token(o.Red<Microsoft.CodeAnalysis.SyntaxNode>().GetFirstToken());

        #endregion

        #region Operators and parentheses

        /// <summary>
        /// The operands and the operator of a binary expression node. A right shift is one RSHIFT token in the new tree and two GT
        /// stream tokens: <c>Op</c> is the first, <c>Gt</c> the second; <c>Gt</c> is null for every other operator.
        /// </summary>
        internal static (XP.ExpressionContext Left, IToken Op, IToken Gt, XP.ExpressionContext Right) BinaryParts(XsOrigin o)
        {
            var b = o.Red<XS.BinaryExpressionSyntax>();
            var gt = (XsSyntaxKind)b.OperatorToken.RawKind == XsSyntaxKind.RSHIFT ? o.SecondToken(b.OperatorToken) : null;
            return (o.Context<XP.ExpressionContext>(b.Left), o.Token(b.OperatorToken), gt, o.Context<XP.ExpressionContext>(b.Right));
        }

        /// <summary>The target, the operator and the value of an assignment expression node.</summary>
        protected static (XP.ExpressionContext Left, IToken Op, XP.ExpressionContext Right) AssignmentParts(XsOrigin o)
        {
            var a = o.Red<XS.AssignmentExpressionSyntax>();
            return (o.Context<XP.ExpressionContext>(a.Left), o.Token(a.OperatorToken), o.Context<XP.ExpressionContext>(a.Right));
        }

        /// <summary>The operator and the operand of a prefix operator node.</summary>
        private static (IToken Op, XP.ExpressionContext Expr) PrefixParts(XsOrigin o)
        {
            var u = o.Red<XS.UnaryExpressionSyntax>();
            return (o.Token(u.OperatorToken), o.Context<XP.ExpressionContext>(u.Operand));
        }

        /// <summary>The operand and the operator of a postfix operator node.</summary>
        private static (XP.ExpressionContext Expr, IToken Op) PostfixParts(XsOrigin o)
        {
            var p = o.Red<XS.PostfixUnaryExpressionSyntax>();
            return (o.Context<XP.ExpressionContext>(p.Operand), o.Token(p.OperatorToken));
        }

        /// <summary>The operand of an AWAIT expression node.</summary>
        private static XP.ExpressionContext AwaitOperand(XsOrigin o) => o.Context<XP.ExpressionContext>(o.Red<XS.AwaitExpressionSyntax>().Expression);

        /// <summary>The expressions inside the parentheses of a parenthesized expression node.</summary>
        private static List<XP.ExpressionContext> ParenExpressions(XsOrigin o)
        {
            var list = new List<XP.ExpressionContext>();
            foreach (var e in o.Red<XS.ParenthesizedExpressionSyntax>().Expressions)
            {
                list.Add(o.Context<XP.ExpressionContext>(e));
            }
            return list;
        }

        #endregion

        #region Member access, element access, arguments and calls

        /// <summary>
        /// <c>_AND(...)</c>, <c>_OR(...)</c>, <c>_XOR(...)</c>, <c>_NOT(...)</c>: the operator, the arguments and the first comma
        /// (null with one argument), from the node (an invocation) or the context.
        /// </summary>
        internal static (IToken Op, IList<XP.ExpressionContext> Exprs, IToken FirstComma) IntrinsicParts(XP.IntrinsicExpressionContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.Op, context._Exprs, context._Exprs.Count > 1 ? context.COMMA()[0].Symbol : null);
            }
            var inv = o.Red<XS.InvocationExpressionSyntax>();
            Microsoft.CodeAnalysis.SeparatedSyntaxList<XS.ArgumentSyntax> args = inv.Arguments;
            var exprs = new List<XP.ExpressionContext>(args.Count);
            foreach (var a in args)
            {
                exprs.Add(o.Context<XP.ExpressionContext>(a.Expression!));
            }
            return (o.Token(((XS.NameExpressionSyntax)inv.Expression).Identifier), exprs, args.Count > 1 ? o.Token(args.GetSeparator(0)) : null);
        }

        /// <summary>
        /// Is the left side of a member access SELF written with a dot (<c>SELF.Name</c>)? Inside a codeblock such an access
        /// reads SELF through a variable of the member. The operator and the expression are those of the context or the node.
        /// </summary>
        internal static bool HasThisReference(IToken op, XP.ExpressionContext expr)
            => op.Type == XSharpLexer.DOT && expr != null && expr.Start == expr.Stop && expr.Start.Type == XSharpLexer.SELF;

        /// <summary>The expression (null for an implicit access: <c>:Name</c>, <c>::Name</c>), the operator and the name of a member access node.</summary>
        internal static (XP.ExpressionContext Expr, IToken Op, XP.SimpleNameContext Name) AccessMemberParts(XsOrigin o)
        {
            if (o.Red<Microsoft.CodeAnalysis.SyntaxNode>() is XS.MemberAccessExpressionSyntax m)
            {
                return (o.Context<XP.ExpressionContext>(m.Expression), o.Token(m.OperatorToken), o.Context<XP.SimpleNameContext>(m.Name));
            }
            var im = o.Red<XS.ImplicitMemberAccessExpressionSyntax>();
            return (null, o.Token(im.OperatorToken), o.Context<XP.SimpleNameContext>(im.Name));
        }

        /// <summary>
        /// The parts of a late bound member access node (<c>expr:&amp;name</c>, <c>expr:&amp;(expr)</c>): the expression (null for an
        /// implicit access), the operator, and either the name or the expression between the parentheses.
        /// </summary>
        internal static (XP.ExpressionContext Left, IToken Op, XP.IdentifierNameContext Name, XP.ExpressionContext Right) AccessMemberLateParts(XsOrigin o)
        {
            XP.ExpressionContext left = null;
            IToken op;
            XS.UnaryExpressionSyntax late;
            if (o.Red<Microsoft.CodeAnalysis.SyntaxNode>() is XS.MemberAccessExpressionSyntax m)
            {
                left = o.Context<XP.ExpressionContext>(m.Expression);
                op = o.Token(m.OperatorToken);
                late = (XS.UnaryExpressionSyntax)m.Name;
            }
            else
            {
                var im = o.Red<XS.ImplicitMemberAccessExpressionSyntax>();
                op = o.Token(im.OperatorToken);
                late = (XS.UnaryExpressionSyntax)im.Name;
            }
            if (late.Operand is XS.ParenthesizedExpressionSyntax pe)
            {
                return (left, op, null, o.Context<XP.ExpressionContext>(pe.Expressions[0]));
            }
            return (left, op, o.Context<XP.IdentifierNameContext>(((XS.NameExpressionSyntax)late.Operand).Identifier), null);
        }

        /// <summary>The expression and the argument list (null without arguments) of an element access node.</summary>
        private static (XP.ExpressionContext Expr, XP.BracketedArgumentListContext ArgList) ArrayAccessParts(XsOrigin o)
        {
            var ea = o.Red<XS.ElementAccessExpressionSyntax>();
            var argList = ea.Arguments.Count == 0 ? null : o.Context<XP.BracketedArgumentListContext>(ea.Arguments[0], XsRole.Arguments);
            return (o.Context<XP.ExpressionContext>(ea.Expression), argList);
        }

        /// <summary>The argument contexts of an argument list, whose node is the list of arguments (<see cref="XsOrigin.Items"/>).</summary>
        private static List<T> ArgumentContexts<T>(XsOrigin o) where T : XSharpParserRuleContext
        {
            var list = new List<T>();
            foreach (var arg in o.Items<XS.ArgumentSyntax>())
            {
                list.Add(o.Context<T>(arg));
            }
            return list;
        }

        /// <summary>The expression of an argument node of an element access.</summary>
        private static XP.ExpressionContext UnnamedArgumentExpr(XsOrigin o) => o.Context<XP.ExpressionContext>(o.Red<XS.ArgumentSyntax>().Expression);

        /// <summary>
        /// The parts of an argument node of a call: <c>REF</c> or <c>OUT</c>, and either the variable of <c>OUT VAR id</c> or
        /// <c>OUT id AS type</c>, the <c>NULL</c> of <c>OUT NULL</c>, or the expression (null for an omitted argument).
        /// </summary>
        private static (IToken RefOut, IToken Null, XP.VaridentifierContext Id, XP.DatatypeContext Type, XP.ExpressionContext Expr) NamedArgumentParts(XsOrigin o)
        {
            var arg = o.Red<XS.ArgumentSyntax>();
            var refOut = o.Token(arg.RefKindKeyword);
            if (o.Token(arg.Identifier) != null || o.Token(arg.VarKeyword) != null || arg.Type != null)
            {
                var type = o.Token(arg.VarKeyword) != null ? null : o.Context<XP.DatatypeContext>(arg.Type);
                var id = o.Context<XP.VaridentifierContext>(arg.Identifier, arg.MKeyword.Node != null ? arg.MKeyword : arg.Identifier);
                return (refOut, null, id, type, null);
            }
            if (refOut != null && refOut.Type == XP.OUT && arg.Expression is XS.LiteralExpressionSyntax nl && o.Token(nl.Token).Type == XP.NULL)
            {
                return (refOut, o.Token(nl.Token), null, null, null);
            }
            return (refOut, null, null, null, o.ContextOpt<XP.ExpressionContext>(arg.Expression));
        }

        /// <summary>The expression and the argument list of a method call node.</summary>
        protected static (XP.ExpressionContext Expr, XP.ArgumentListContext ArgList) MethodCallParts(XsOrigin o)
        {
            var inv = o.Red<XS.InvocationExpressionSyntax>();
            return (o.Context<XP.ExpressionContext>(inv.Expression), o.Own<XP.ArgumentListContext>(XsRole.CallArguments));
        }

        /// <summary>The function name token (<c>ARRAY</c>, <c>DATE</c>, <c>DATETIME</c>) and the argument list of an xBase function call node.</summary>
        internal static (IToken Token, XP.ArgumentListContext ArgList) XFunctionParts(XsOrigin o)
        {
            var inv = o.Red<XS.InvocationExpressionSyntax>();
            return (o.Token(((XS.NameExpressionSyntax)inv.Expression).Identifier), o.Own<XP.ArgumentListContext>(XsRole.CallArguments));
        }

        #endregion

        #region Conditional access, bound expressions and IIF

        /// <summary>
        /// The expression before the <c>?</c> and the bound expression after it of a conditional access node; <typeparamref name="T"/>
        /// is the context of the expression before the <c>?</c> (an expression, or a bound expression inside a bound expression).
        /// </summary>
        private static (T Left, XP.BoundExpressionContext Right) CondAccessParts<T>(XsOrigin o) where T : XSharpParserRuleContext
        {
            var ca = o.Red<XS.ConditionalAccessExpressionSyntax>();
            return (o.Context<T>(ca.Expression), o.Context<XP.BoundExpressionContext>(ca.WhenNotNull));
        }

        /// <summary>The bound expression and the name of a member access node inside a bound expression.</summary>
        private static (XP.BoundExpressionContext Expr, XP.SimpleNameContext Name) BoundAccessMemberParts(XsOrigin o)
        {
            var m = o.Red<XS.MemberAccessExpressionSyntax>();
            return (o.Context<XP.BoundExpressionContext>(m.Expression), o.Context<XP.SimpleNameContext>(m.Name));
        }

        /// <summary>The bound expression and the argument list (null without arguments) of an element access node inside a bound expression.</summary>
        private static (XP.BoundExpressionContext Expr, XP.BracketedArgumentListContext ArgList) BoundArrayAccessParts(XsOrigin o)
        {
            var ea = o.Red<XS.ElementAccessExpressionSyntax>();
            var argList = ea.Arguments.Count == 0 ? null : o.Context<XP.BracketedArgumentListContext>(ea.Arguments[0], XsRole.Arguments);
            return (o.Context<XP.BoundExpressionContext>(ea.Expression), argList);
        }

        /// <summary>The bound expression and the argument list of a method call node inside a bound expression.</summary>
        private static (XP.BoundExpressionContext Expr, XP.ArgumentListContext ArgList) BoundMethodCallParts(XsOrigin o)
        {
            var inv = o.Red<XS.InvocationExpressionSyntax>();
            return (o.Context<XP.BoundExpressionContext>(inv.Expression), o.Own<XP.ArgumentListContext>(XsRole.CallArguments));
        }

        /// <summary>The name of a member binding node (<c>:Name</c> right after the <c>?</c>).</summary>
        private static XP.SimpleNameContext BindMemberName(XsOrigin o) => o.Context<XP.SimpleNameContext>(o.Red<XS.MemberBindingExpressionSyntax>().Name);

        /// <summary>An element binding node (<c>[i]</c> right after the <c>?</c>).</summary>
        private void LowerBindArrayAccess(XsNode n)
        {
            var o = n.Origin;
            var eb = o.Red<XS.ElementBindingExpressionSyntax>();
            n.Put(_syntaxFactory.ElementBindingExpression(eb.Arguments.Count == 0
                ? EmptyBracketedArgumentList()
                : o.Node(eb.Arguments[0], XsRole.Arguments).Get<BracketedArgumentListSyntax>()));
        }

        /// <summary>The <c>iif</c> context of an <c>iifExpression</c>: both are built from the IIF node.</summary>
        private static XP.IifContext IifOf(XsOrigin o) => o.Own<XP.IifContext>(XsRole.Value);

        /// <summary>The condition and the true and false expressions (null when omitted) of an IIF node.</summary>
        private static (XP.ExpressionContext Cond, XP.ExpressionContext TrueExpr, XP.ExpressionContext FalseExpr) IifParts(XsOrigin o)
        {
            var args = o.Red<XS.InvocationExpressionSyntax>().Arguments;
            return (o.Context<XP.ExpressionContext>(args[0].Expression), o.ContextOpt<XP.ExpressionContext>(args[1].Expression),
                o.ContextOpt<XP.ExpressionContext>(args[2].Expression));
        }

        #endregion

        #region Casts, conversions and type operators

        /// <summary>The type and the expression of a cast node (<c>(type) expr</c>).</summary>
        internal static (XP.DatatypeContext Type, XP.ExpressionContext Expr) TypeCastParts(XsOrigin o)
        {
            var c = o.Red<XS.CastExpressionSyntax>();
            return (o.Context<XP.DatatypeContext>(c.Type), o.Context<XP.ExpressionContext>(c.Expression));
        }

        /// <summary>
        /// The parts of an <c>IS</c> or <c>ASTYPE</c> node: the operator, the <c>NOT</c> and <c>NULL</c> of <c>IS NOT? NULL</c>, the
        /// type, the variable of <c>IS type VAR id</c> and the expression.
        /// </summary>
        private static (IToken Op, IToken Not, IToken Null, XP.DatatypeContext Type, XP.VaridentifierContext Id, XP.ExpressionContext Expr) TypeCheckParts(XsOrigin o)
        {
            if (o.Red<XS.ExpressionSyntax>() is XS.AsTypeExpressionSyntax at)
            {
                return (o.Token(at.AsTypeKeyword), null, null, o.Context<XP.DatatypeContext>(at.Type), null, o.Context<XP.ExpressionContext>(at.Expression));
            }
            var ip = o.Red<XS.IsPatternExpressionSyntax>();
            var isNull = o.Token(ip.NullKeyword);
            return (o.Token(ip.IsKeyword), o.Token(ip.NotKeyword), isNull,
                isNull != null ? null : o.Context<XP.DatatypeContext>(ip.Type),
                o.Token(ip.VarKeyword) != null ? o.Context<XP.VaridentifierContext>(ip.Designation) : null,
                o.Context<XP.ExpressionContext>(ip.Expression));
        }

        /// <summary>The operand of a STACKALLOC node.</summary>
        private static XP.ExpressionContext StackAllocOperand(XsOrigin o) => o.Context<XP.ExpressionContext>(o.Red<XS.StackAllocExpressionSyntax>().Expression);

        /// <summary>The keyword (<c>CHECKED</c> or <c>UNCHECKED</c>) and the expression of a CHECKED call node.</summary>
        private static (IToken Keyword, XP.ExpressionContext Expr) CheckedParts(XsOrigin o)
        {
            var inv = o.Red<XS.InvocationExpressionSyntax>();
            return (o.Token(((XS.NameExpressionSyntax)inv.Expression).Identifier), o.Context<XP.ExpressionContext>(inv.Arguments[0].Expression));
        }

        /// <summary>The keyword and the type argument (null for <c>DEFAULT()</c>) of a TYPEOF, SIZEOF, DEFAULT or NULL call node.</summary>
        internal static (IToken Keyword, XP.DatatypeContext Type) TypeArgumentParts(XsOrigin o)
        {
            var inv = o.Red<XS.InvocationExpressionSyntax>();
            var args = inv.Arguments;
            // the keyword is a name, or the literal NULL
            return (o.Token(inv.Expression.GetFirstToken()),
                o.ContextOpt<XP.DatatypeContext>(args.Count == 1 ? args[0].Expression : null));
        }

        /// <summary>
        /// The native or xBase type (one of them is null) and the expression of a conversion or cast call node:
        /// <c>type(expr)</c>, <c>type(_CAST, expr)</c> or <c>__CastClass(type, expr)</c>.
        /// </summary>
        internal static (XP.NativeTypeContext Type, XP.XbaseTypeContext XType, XP.ExpressionContext Expr) VoConversionParts(XsOrigin o)
        {
            var inv = o.Red<XS.InvocationExpressionSyntax>();
            var args = inv.Arguments;
            var keyword = ((XS.NameExpressionSyntax)inv.Expression).Identifier;
            // __CastClass(type, expr) has the type as first argument, type(_CAST, expr) has _CAST there
            var typeToken = o.Token(keyword).Type == XP.CASTCLASS ? ((XS.NameExpressionSyntax)args[0].Expression).Identifier : keyword;
            var type = o.Context<XSharpParserRuleContext>(typeToken);
            return (type as XP.NativeTypeContext, type as XP.XbaseTypeContext, o.Context<XP.ExpressionContext>(args[args.Count - 1].Expression));
        }

        /// <summary>The type and the expression of a PTR(type, expr) node.</summary>
        private static (XP.DatatypeContext Type, XP.ExpressionContext Expr) VoCastPtrParts(XsOrigin o)
        {
            var args = o.Red<XS.InvocationExpressionSyntax>().Arguments;
            return (o.Context<XP.DatatypeContext>(args[0].Expression), o.Context<XP.ExpressionContext>(args[1].Expression));
        }

        #endregion

        #region Literal arrays, anonymous types and tuples

        /// <summary>
        /// The context inside a primary that is built from the same node (<c>literalArray</c>, <c>anonType</c>, <c>tupleExpr</c>):
        /// both are built from the expression node.
        /// </summary>
        private static T InnerContext<T>(XsOrigin o) where T : XSharpParserRuleContext => o.Own<T>(XsRole.Value);

        /// <summary>The element type (null for an untyped array) and the elements of a literal array node.</summary>
        internal static (XP.DatatypeContext Type, List<XP.ArrayElementContext> Elements) LiteralArrayParts(XsOrigin o)
        {
            var la = o.Red<XS.LiteralArrayExpressionSyntax>();
            var elements = new List<XP.ArrayElementContext>();
            foreach (var e in la.Elements)
            {
                elements.Add(o.Context<XP.ArrayElementContext>(e));
            }
            return (o.ContextOpt<XP.DatatypeContext>(la.ElementType), elements);
        }

        /// <summary>The expression of an element node of a literal array, null for an omitted element.</summary>
        internal static XP.ExpressionContext ArrayElementExpr(XsOrigin o)
            => o.ContextOpt<XP.ExpressionContext>(o.Red<XS.ArgumentSyntax>().Expression);

        /// <summary>The member contexts of an anonymous type node or the argument contexts of a tuple node.</summary>
        private static List<T> AnonymousMembers<T>(XsOrigin o) where T : XSharpParserRuleContext
        {
            var node = o.Red<XS.ExpressionSyntax>();
            var members = node is XS.TupleExpressionSyntax te ? te.Arguments : ((XS.AnonymousObjectCreationExpressionSyntax)node).Members;
            var list = new List<T>();
            foreach (var m in members)
            {
                list.Add(o.Context<T>(m));
            }
            return list;
        }

        /// <summary>The name (null without <c>Name :=</c>) and the expression of a member node of an anonymous type or a tuple.</summary>
        private static (XP.IdentifierNameContext Name, XP.ExpressionContext Expr) AnonymousMemberParts(XsOrigin o)
        {
            var m = o.Red<XS.AnonymousMemberSyntax>();
            return (o.ContextOpt<XP.IdentifierNameContext>(m.Name), o.Context<XP.ExpressionContext>(m.Expression));
        }

        #endregion

        #region Constructor calls and initializers

        /// <summary>The type, the argument list and the initializer (null without one) of an object creation node.</summary>
        private static (XP.DatatypeContext Type, XP.ArgumentListContext ArgList, XP.ObjectOrCollectioninitializerContext Init) CtorCallParts(XsOrigin o)
        {
            var oc = o.Red<XS.ObjectCreationExpressionSyntax>();
            return (o.Context<XP.DatatypeContext>(oc.Type), o.Own<XP.ArgumentListContext>(XsRole.CallArguments),
                o.ContextOpt<XP.ObjectOrCollectioninitializerContext>(oc.Initializer));
        }

        /// <summary>
        /// The name, the <c>REF</c> or <c>OUT</c> and the expression of an argument node used as an array size. The name is
        /// always null: the new tree has no named arguments (<c>name := expr</c>), the bridge leaves them to ANTLR.
        /// </summary>
        private static (XP.IdentifierNameContext Name, IToken RefOut, XP.ExpressionContext Expr) ArraySizeParts(XsOrigin o)
        {
            var (refOut, _, _, _, expr) = NamedArgumentParts(o);
            return (null, refOut, expr);
        }

        /// <summary>The delegate type, the object and the method name of a delegate creation node (<c>type{obj, @name()}</c>).</summary>
        private static (XP.DatatypeContext Type, XP.ExpressionContext Obj, XP.NameContext Func) DelegateCtorCallParts(XsOrigin o)
        {
            var oc = o.Red<XS.ObjectCreationExpressionSyntax>();
            var func = (XS.InvocationExpressionSyntax)((XS.UnaryExpressionSyntax)oc.Arguments[1].Expression).Operand;
            return (o.Context<XP.DatatypeContext>(oc.Type), o.Context<XP.ExpressionContext>(oc.Arguments[0].Expression),
                o.Context<XP.NameContext>(func.Expression));
        }

        /// <summary>
        /// The <c>objectinitializer</c> or <c>collectioninitializer</c> of an initializer node: built from the same node as the
        /// <c>objectOrCollectioninitializer</c> around it.
        /// </summary>
        private static XSharpParserRuleContext InitializerInner(XsOrigin o) => o.Own<XSharpParserRuleContext>(XsRole.Value);

        /// <summary>The member initializer contexts of an object initializer node.</summary>
        private static List<XP.MemberinitializerContext> ObjectInitializerMembers(XsOrigin o)
        {
            var list = new List<XP.MemberinitializerContext>();
            foreach (var m in o.Red<XS.ObjectInitializerExpressionSyntax>().Members)
            {
                list.Add(o.Context<XP.MemberinitializerContext>(m));
            }
            return list;
        }

        /// <summary>The <c>initializerMember</c> contexts of a collection initializer node (also of a <c>complexInitExpr</c>).</summary>
        private static List<XP.InitializerMemberContext> CollectionInitializerMembers(XsOrigin o)
        {
            var list = new List<XP.InitializerMemberContext>();
            foreach (var e in o.Red<XS.CollectionInitializerExpressionSyntax>().Elements)
            {
                list.Add(o.Context<XP.InitializerMemberContext>(e, XsRole.Initializer));
            }
            return list;
        }

        /// <summary>The name and the <c>initializervalue</c> of a member initializer node.</summary>
        private static (XP.IdentifierNameContext Name, XP.InitializervalueContext Expr) MemberinitializerParts(XsOrigin o)
        {
            var m = o.Red<XS.MemberInitializerSyntax>();
            return (o.Context<XP.IdentifierNameContext>(m.Name), o.Context<XP.InitializervalueContext>(m.Value, XsRole.Initializer));
        }

        /// <summary>
        /// The context inside an <c>initializervalue</c> or an <c>initializerMember</c> (the expression, the nested initializer or
        /// the <c>complexInitExpr</c>): built from the same node.
        /// </summary>
        private static XSharpParserRuleContext InitializerContent(XsOrigin o) => o.Own<XSharpParserRuleContext>(XsRole.Node);

        #endregion

        #region Codeblocks, lambdas and anonymous methods

        /// <summary>
        /// The parts of a codeblock or lambda node: the <c>||</c> (one token) or the two pipes, the <c>=&gt;</c>, the parameter
        /// list (null without parameters) and the body.
        /// </summary>
        private static (IToken Or, IToken P1, IToken P2, IToken Lambda, XP.LambdaParameterListContext ParamList, XP.CodeblockCodeContext Code) CodeblockParts(XsOrigin o)
        {
            var paramList = LambdaParameters(o).Count > 0 ? o.Own<XP.LambdaParameterListContext>(XsRole.LambdaParameters) : null;
            var code = o.Own<XP.CodeblockCodeContext>(XsRole.Code);
            if (o.Red<XS.ExpressionSyntax>() is XS.CodeblockExpressionSyntax cb)
            {
                var open = o.Token(cb.OpenPipeToken);
                bool isOr = open?.Type == XP.OR;
                return (isOr ? open : null, isOr ? null : open, o.Token(cb.ClosePipeToken), o.Token(cb.ArrowToken), paramList, code);
            }
            return (null, null, null, o.Token(o.Red<XS.LambdaExpressionSyntax>().ArrowToken), paramList, code);
        }

        /// <summary>Is this a codeblock, not a lambda? A <c>=&gt;</c> makes a lambda, also behind the pipes of a codeblock.</summary>
        internal static bool IsCodeblock(XP.CodeblockContext context)
        {
            if (context.XsOrigin == null)
            {
                return context.IsCodeBlock;
            }
            return context.XsOrigin.Red<XS.ExpressionSyntax>() is XS.CodeblockExpressionSyntax cb && cb.ArrowToken.Node == null;
        }

        /// <summary>The parameter nodes of a codeblock, lambda or anonymous method node.</summary>
        private static Microsoft.CodeAnalysis.SeparatedSyntaxList<XS.LambdaParameterSyntax> LambdaParameters(XsOrigin o)
        {
            switch (o.Red<XS.ExpressionSyntax>())
            {
                case XS.CodeblockExpressionSyntax cb:
                    return cb.Parameters;
                case XS.LambdaExpressionSyntax l:
                    return l.Parameters;
                default:
                    return o.Red<XS.AnonymousMethodExpressionSyntax>().Parameters;
            }
        }

        /// <summary>The name and the type (null for an untyped parameter) of the parameters of a codeblock or lambda.</summary>
        private static List<(XP.IdentifierContext Id, XP.DatatypeContext Type)> CodeblockParameters(XP.CodeblockContext context)
        {
            var list = new List<(XP.IdentifierContext, XP.DatatypeContext)>();
            if (context.XsOrigin != null)
            {
                var o = context.XsOrigin;
                foreach (var p in LambdaParameters(o))
                {
                    list.Add((o.Context<XP.IdentifierContext>(p.Identifier), o.ContextOpt<XP.DatatypeContext>(p.Type)));
                }
            }
            else if (context.LambdaParamList?.ImplicitParams != null)
            {
                foreach (var id in context.LambdaParamList.ImplicitParams._Ids)
                {
                    list.Add((id, null));
                }
            }
            else if (context.LambdaParamList?.ExplicitParams != null)
            {
                foreach (var p in context.LambdaParamList.ExplicitParams._Params)
                {
                    list.Add((p.Id, p.Type));
                }
            }
            return list;
        }

        /// <summary>
        /// The <c>codeblockParamList</c> (names) or <c>explicitAnonymousFunctionParamList</c> (typed) in the parameter list of a
        /// codeblock or lambda: built from the same node.
        /// </summary>
        private static XSharpParserRuleContext LambdaParameterListInner(XsOrigin o) => o.Own<XSharpParserRuleContext>(XsRole.ParameterList);

        /// <summary>The names of an untyped parameter list.</summary>
        internal static List<XP.IdentifierContext> CodeblockParamIds(XsOrigin o)
        {
            var list = new List<XP.IdentifierContext>();
            foreach (var p in LambdaParameters(o))
            {
                list.Add(o.Context<XP.IdentifierContext>(p.Identifier));
            }
            return list;
        }

        /// <summary>The parameters of a typed parameter list.</summary>
        internal static List<XP.ExplicitAnonymousFunctionParameterContext> ExplicitParams(XsOrigin o)
        {
            var list = new List<XP.ExplicitAnonymousFunctionParameterContext>();
            foreach (var p in LambdaParameters(o))
            {
                list.Add(o.Context<XP.ExplicitAnonymousFunctionParameterContext>(p));
            }
            return list;
        }

        /// <summary>The name, the modifiers (registered by their token, <c>AS</c> or <c>REF</c>, ...) and the type of a typed parameter node.</summary>
        internal static (XP.IdentifierContext Id, XP.ParameterDeclModsContext Mod, XP.DatatypeContext Type) ExplicitParamParts(XsOrigin o)
        {
            var p = o.Red<XS.LambdaParameterSyntax>();
            var mod = o.Token(p.AsKeyword) != null ? p.AsKeyword : p.Modifier;
            return (o.Context<XP.IdentifierContext>(p.Identifier), o.Context<XP.ParameterDeclModsContext>(mod), o.Context<XP.DatatypeContext>(p.Type));
        }

        /// <summary>
        /// The expressions and the statement block (null without one) of a codeblock, lambda or anonymous method node, or of a macro
        /// node (the body of a macro of the full macro compiler, which has no statement block).
        /// </summary>
        private static (Microsoft.CodeAnalysis.SeparatedSyntaxList<XS.ExpressionSyntax> Expressions, XS.StatementBlockSyntax Block) CodeblockBody(XsOrigin o)
        {
            switch (o.Red<XS.XsSyntaxNode>())
            {
                case XS.CodeblockExpressionSyntax cb:
                    return (cb.Expressions, cb.Block);
                case XS.LambdaExpressionSyntax l:
                    return (l.Expressions, l.Block);
                case XS.MacroScriptSyntax m:
                    return (m.Expressions, null);
                default:
                    var am = o.Red<XS.AnonymousMethodExpressionSyntax>();
                    return (am.Expressions, am.Block);
            }
        }

        /// <summary>
        /// The body of a codeblock, lambda or anonymous method node: one expression, a statement block or an expression list; all
        /// null for an empty body.
        /// </summary>
        internal static (XP.ExpressionContext Expr, XP.StatementBlockContext StmtBlk, XP.CodeblockExprListContext ExprList) CodeblockCodeParts(XsOrigin o)
        {
            var (exprs, block) = CodeblockBody(o);
            if (block != null)
            {
                return (null, o.Context<XP.StatementBlockContext>(block), null);
            }
            if (exprs.Count > 1)
            {
                return (null, null, o.Own<XP.CodeblockExprListContext>(XsRole.ExpressionList));
            }
            return (exprs.Count == 1 ? o.Context<XP.ExpressionContext>(exprs[0]) : null, null, null);
        }

        /// <summary>
        /// The expressions of an expression list body: those in front of the last one, without omitted ones, and the last one,
        /// which is the value.
        /// </summary>
        private static (List<XP.ExpressionContext> Exprs, XP.ExpressionContext ReturnExpr) CodeblockExprListParts(XsOrigin o)
        {
            var exprs = CodeblockBody(o).Expressions;
            var list = new List<XP.ExpressionContext>();
            for (int i = 0; i < exprs.Count - 1; i++)
            {
                if (exprs[i] is not XS.OmittedExpressionSyntax)
                {
                    list.Add(o.Context<XP.ExpressionContext>(exprs[i]));
                }
            }
            return (list, o.Context<XP.ExpressionContext>(exprs[exprs.Count - 1]));
        }

        /// <summary><c>ASYNC</c>, <c>DELEGATE</c>, the parameter list (null without parameters) and the body of an anonymous method node.</summary>
        private static (IToken Async, IToken Delegate, XP.ExplicitAnonymousFunctionParamListContext ParamList, XP.CodeblockCodeContext Code) AnonymousMethodParts(XsOrigin o)
        {
            var am = o.Red<XS.AnonymousMethodExpressionSyntax>();
            return (o.Token(am.AsyncKeyword), o.Token(am.DelegateKeyword),
                am.Parameters.Count > 0 ? o.Own<XP.ExplicitAnonymousFunctionParamListContext>(XsRole.ParameterList) : null,
                o.Own<XP.CodeblockCodeContext>(XsRole.Code));
        }

        /// <summary>
        /// A macro of the full macro compiler (<c>macroScript</c>): the codeblock when the macro is one codeblock or lambda, otherwise
        /// the codeblock body; the other one is null. From the macro node or the context.
        /// </summary>
        internal static (XP.CodeblockContext CbExpr, XP.CodeblockCodeContext Code) MacroScriptParts(XP.MacroScriptContext context)
        {
            var o = context.XsOrigin;
            if (o == null)
            {
                return (context.CbExpr, context.Code);
            }
            return o.Red<XS.MacroScriptSyntax>().Codeblock != null
                ? (o.Own<XP.CodeblockContext>(XsRole.Value), null)
                : (null, o.Own<XP.CodeblockCodeContext>(XsRole.Code));
        }

        #endregion

        #region LINQ

        /// <summary>The <c>linqQuery</c> inside the primary of a query: built from the same node.</summary>
        private static XP.LinqQueryContext LinqQuery(XsOrigin o) => o.Own<XP.LinqQueryContext>(XsRole.Value);

        /// <summary>The first FROM clause and the body of a query.</summary>
        private static (XP.FromClauseContext From, XP.QueryBodyContext Body) LinqQueryParts(XsOrigin o)
        {
            var q = o.Red<XS.QueryExpressionSyntax>();
            return (o.Context<XP.FromClauseContext>(q.FromClause), o.Context<XP.QueryBodyContext>(q.Body));
        }

        /// <summary>The <c>fromClause</c> inside a <c>fromBodyClause</c>: built from the same node.</summary>
        private static XP.FromClauseContext BodyFromClause(XsOrigin o) => o.Own<XP.FromClauseContext>(XsRole.Node);

        /// <summary>The parts of a FROM clause: the range variable, its type (null without one) and the source.</summary>
        private static (XP.IdentifierContext Id, XP.TypeNameContext Type, XP.ExpressionContext Expr) FromClauseParts(XsOrigin o)
        {
            var f = o.Red<XS.FromClauseSyntax>();
            return (o.Context<XP.IdentifierContext>(f.Identifier), o.ContextOpt<XP.TypeNameContext>(f.Type), o.Context<XP.ExpressionContext>(f.Expression));
        }

        /// <summary>
        /// The parts of a query body: the clauses (of a FROM clause the <c>fromBodyClause</c> around the <c>fromClause</c>), the
        /// final SELECT or GROUP clause and the continuation (null without one).
        /// </summary>
        private static (IList<XP.QueryBodyClauseContext> Clauses, XP.SelectOrGroupclauseContext SelectOrGroup, XP.QueryContinuationContext Continuation) QueryBodyParts(XsOrigin o)
        {
            var b = o.Red<XS.QueryBodySyntax>();
            var clauses = new List<XP.QueryBodyClauseContext>();
            foreach (var c in b.Clauses)
            {
                clauses.Add(o.Context<XP.QueryBodyClauseContext>(c, c is XS.FromClauseSyntax ? XsRole.Member : XsRole.Node));
            }
            return (clauses, o.Context<XP.SelectOrGroupclauseContext>(b.SelectOrGroup), o.ContextOpt<XP.QueryContinuationContext>(b.Continuation));
        }

        /// <summary>The range variable and the value of a LET clause.</summary>
        private static (XP.IdentifierContext Id, XP.ExpressionContext Expr) LetClauseParts(XsOrigin o)
        {
            var l = o.Red<XS.LetClauseSyntax>();
            return (o.Context<XP.IdentifierContext>(l.Identifier), o.Context<XP.ExpressionContext>(l.Expression));
        }

        /// <summary>The keyword and the condition of a WHERE clause.</summary>
        private static (IToken Where, XP.ExpressionContext Expr) WhereClauseParts(XsOrigin o)
        {
            var w = o.Red<XS.WhereClauseSyntax>();
            return (o.Token(w.WhereKeyword), o.Context<XP.ExpressionContext>(w.Condition));
        }

        /// <summary>The keywords of a JOIN clause.</summary>
        private static (IToken Join, IToken In, IToken On, IToken EqualsKeyword) JoinClauseKeywords(XsOrigin o)
        {
            var j = o.Red<XS.JoinClauseSyntax>();
            return (o.Token(j.JoinKeyword), o.Token(j.InKeyword), o.Token(j.OnKeyword), o.Token(j.EqualsKeyword));
        }

        /// <summary>
        /// The parts of a JOIN clause: the range variable, its type (null without one), the source, the two keys and the INTO part
        /// (null without one), which has no node of its own and is registered by its keyword.
        /// </summary>
        private static (XP.IdentifierContext Id, XP.TypeNameContext Type, XP.ExpressionContext Expr, XP.ExpressionContext OnExpr, XP.ExpressionContext EqExpr, XP.JoinIntoClauseContext Into) JoinClauseParts(XsOrigin o)
        {
            var j = o.Red<XS.JoinClauseSyntax>();
            return (o.Context<XP.IdentifierContext>(j.Identifier), o.ContextOpt<XP.TypeNameContext>(j.Type),
                o.Context<XP.ExpressionContext>(j.InExpression), o.Context<XP.ExpressionContext>(j.LeftExpression),
                o.Context<XP.ExpressionContext>(j.RightExpression),
                o.Token(j.IntoKeyword) != null ? o.Context<XP.JoinIntoClauseContext>(j.IntoKeyword) : null);
        }

        /// <summary>The keyword and the range variable of the INTO part of a JOIN clause.</summary>
        private static (IToken Into, XP.IdentifierContext Id) JoinIntoParts(XsOrigin o)
        {
            var j = o.Red<XS.JoinClauseSyntax>();
            return (o.Token(j.IntoKeyword), o.Context<XP.IdentifierContext>(j.IntoIdentifier));
        }

        /// <summary>The keyword and the orderings of an ORDERBY clause.</summary>
        private static (IToken OrderBy, IList<XP.OrderingContext> Orders) OrderByParts(XsOrigin o)
        {
            var node = o.Red<XS.OrderByClauseSyntax>();
            var orders = new List<XP.OrderingContext>();
            foreach (var ordering in node.Orderings)
            {
                orders.Add(o.Context<XP.OrderingContext>(ordering));
            }
            return (o.Token(node.OrderByKeyword), orders);
        }

        /// <summary>The expression and the direction (null without one) of an ordering.</summary>
        private static (XP.ExpressionContext Expr, IToken Direction) OrderingParts(XsOrigin o)
        {
            var ordering = o.Red<XS.OrderingSyntax>();
            return (o.Context<XP.ExpressionContext>(ordering.Expression), o.Token(ordering.AscendingOrDescendingKeyword));
        }

        /// <summary>The keyword and the expression of a SELECT clause.</summary>
        private static (IToken Select, XP.ExpressionContext Expr) SelectClauseParts(XsOrigin o)
        {
            var s = o.Red<XS.SelectClauseSyntax>();
            return (o.Token(s.SelectKeyword), o.Context<XP.ExpressionContext>(s.Expression));
        }

        /// <summary>The keywords and the two expressions of a GROUP ... BY clause.</summary>
        private static (IToken Group, XP.ExpressionContext Expr, IToken By, XP.ExpressionContext ByExpr) GroupClauseParts(XsOrigin o)
        {
            var g = o.Red<XS.GroupClauseSyntax>();
            return (o.Token(g.GroupKeyword), o.Context<XP.ExpressionContext>(g.GroupExpression), o.Token(g.ByKeyword), o.Context<XP.ExpressionContext>(g.ByExpression));
        }

        /// <summary>The keyword, the range variable and the body of a query continuation (INTO).</summary>
        private static (IToken Into, XP.IdentifierContext Id, XP.QueryBodyContext Body) QueryContinuationParts(XsOrigin o)
        {
            var c = o.Red<XS.QueryContinuationSyntax>();
            return (o.Token(c.IntoKeyword), o.Context<XP.IdentifierContext>(c.Identifier), o.Context<XP.QueryBodyContext>(c.Body));
        }

        #endregion

        #region Names and data types

        /// <summary>The dimensions of a variable: the origin is the list of the arguments.</summary>
        internal static List<XP.ExpressionContext> ArraySubParts(XsOrigin o)
        {
            var indices = new List<XP.ExpressionContext>();
            foreach (var arg in o.Items<XS.ArgumentSyntax>())
            {
                indices.Add(o.Context<XP.ExpressionContext>(arg.Expression));
            }
            return indices;
        }

        /// <summary>The generic arguments, or for an unbound generic type (<c>Dictionary&lt;,&gt;</c>) no types and the number of its commas.</summary>
        internal static (IList<XP.DatatypeContext> Types, int Commas) GenericArguments(XsOrigin o)
        {
            var types = new List<XP.DatatypeContext>();
            var arguments = o.Red<XS.TypeArgumentListSyntax>().Arguments;
            foreach (var type in arguments)
            {
                if (type is not XS.OmittedTypeArgumentSyntax)
                {
                    types.Add(o.Context<XP.DatatypeContext>(type));
                }
            }
            return (types, types.Count == 0 ? arguments.SeparatorCount : 0);
        }

        /// <summary>The parts of <c>a.b</c>: a qualified name, or a member access where the new parser read an expression.</summary>
        internal static (XP.NameContext Left, XP.SimpleNameContext Right) QualifiedNameParts(XsOrigin o)
        {
            if (o.Red<Microsoft.CodeAnalysis.SyntaxNode>() is XS.MemberAccessExpressionSyntax m)
            {
                return (o.Context<XP.NameContext>(m.Expression, XsRole.Name), o.Context<XP.SimpleNameContext>(m.Name, XsRole.SimpleName));
            }
            var q = o.Red<XS.QualifiedNameSyntax>();
            return (o.Context<XP.NameContext>(q.Left, XsRole.Name), o.Context<XP.SimpleNameContext>(q.Right, XsRole.SimpleName));
        }

        internal static (XP.NameDotContext Left, XP.SimpleNameContext Right) QualifiedNameDotParts(XsOrigin o)
        {
            var q = o.Red<XS.QualifiedNameSyntax>();
            return (o.Context<XP.NameDotContext>(q.Left, XsRole.Name), o.Context<XP.SimpleNameContext>(q.Right, XsRole.SimpleName));
        }

        internal static (XP.IdentifierNameContext Alias, XP.SimpleNameContext Right) AliasQualifiedNameParts(XsOrigin o)
        {
            var a = o.Red<XS.AliasQualifiedNameSyntax>();
            return (o.Context<XP.IdentifierNameContext>(a.Alias, XsRole.Name), o.Context<XP.SimpleNameContext>(a.Name, XsRole.SimpleName));
        }

        internal static (IToken Global, XP.SimpleNameContext Right) GlobalQualifiedNameParts(XsOrigin o)
        {
            var a = o.Red<XS.AliasQualifiedNameSyntax>();
            return (o.Token(a.Alias), o.Context<XP.SimpleNameContext>(a.Name, XsRole.SimpleName));
        }

        internal static XP.AliasedNameContext AliasedNamePart(XsOrigin o) => o.Own<XP.AliasedNameContext>(XsRole.AliasedName);

        /// <summary>The simple name of a name node: a name expression, or a name without an alias.</summary>
        internal static XP.SimpleNameContext SimpleNamePart(XsOrigin o) => o.Own<XP.SimpleNameContext>(XsRole.SimpleName);

        internal static XP.IdentifierNameContext IdentifierNamePart(XsOrigin o) => o.Own<XP.IdentifierNameContext>(XsRole.Name);

        internal static XP.IdentifierContext IdentifierPart(XsOrigin o) => o.Own<XP.IdentifierContext>(XsRole.Identifier);

        internal static (XP.IdentifierContext Id, XP.GenericArgumentListContext GenericArgList) SimpleNameParts(XsOrigin o)
        {
            // every form of a simple name starts with its identifier
            var node = o.Red<Microsoft.CodeAnalysis.SyntaxNode>();
            return (o.Context<XP.IdentifierContext>(node.GetFirstToken(), XsRole.Identifier),
                o.ContextOpt<XP.GenericArgumentListContext>((node as XS.GenericNameSyntax)?.TypeArgumentList));
        }

        /// <summary>The name of a type name, or its native or xBase type (a keyword).</summary>
        internal static XSharpParserRuleContext TypeNamePart(XsOrigin o)
            => (XSharpParserRuleContext)o.OwnOpt<XP.NameContext>(XsRole.Name)
                ?? o.Context<XSharpParserRuleContext>(o.Red<Microsoft.CodeAnalysis.SyntaxNode>().GetFirstToken());

        /// <summary>The type name of a data type that is nothing but a type name, and of a type used as an expression.</summary>
        internal static XP.TypeNameContext OwnTypeName(XsOrigin o) => o.Own<XP.TypeNameContext>(XsRole.TypeName);

        /// <summary>The type name inside a pointer, nullable or ARRAY OF type.</summary>
        internal static XP.TypeNameContext ElementTypeName(XsOrigin o)
            => o.Context<XP.TypeNameContext>(o.Red<XS.TypeSyntax>() switch
            {
                XS.PointerTypeSyntax p => p.ElementType,
                XS.NullableTypeSyntax n => n.ElementType,
                var type => ((XS.ArrayOfTypeSyntax)type).ElementType,
            }, XsRole.TypeName);

        /// <summary>The parts of <c>T[]</c>: an array type, or an element access without indices where the new parser read an expression.</summary>
        internal static (XP.TypeNameContext TypeName, IList<XP.ArrayRankContext> Ranks) ArrayDatatypeParts(XsOrigin o)
        {
            var ranks = new List<XP.ArrayRankContext>();
            var node = o.Red<Microsoft.CodeAnalysis.SyntaxNode>();
            if (node is XS.ArrayTypeSyntax a)
            {
                foreach (var rank in a.RankSpecifiers)
                {
                    ranks.Add(o.Context<XP.ArrayRankContext>(rank));
                }
                return (o.Context<XP.TypeNameContext>(a.ElementType, XsRole.TypeName), ranks);
            }
            while (node is XS.ElementAccessExpressionSyntax ea)
            {
                ranks.Insert(0, o.Context<XP.ArrayRankContext>(ea.OpenBracketToken));
                node = ea.Expression;
            }
            return (o.Context<XP.TypeNameContext>(node, XsRole.TypeName), ranks);
        }

        /// <summary>The rank of an array type: the <c>[]</c> that VO reads as one string token, or the number of commas.</summary>
        internal static (IToken String, int Commas) ArrayRankParts(XsOrigin o)
        {
            if (o.Red<Microsoft.CodeAnalysis.SyntaxNode>() is XS.ElementAccessExpressionSyntax ea)
            {
                return (null, ea.Arguments.SeparatorCount);
            }
            var rank = o.Red<XS.ArrayRankSpecifierSyntax>();
            var open = o.Token(rank.OpenBracketToken);
            return (open.Type == XP.BRACKETED_STRING_CONST ? open : null, rank.Commas.Count);
        }

        internal static XP.TupleTypeContext TupleTypePart(XsOrigin o) => o.Own<XP.TupleTypeContext>(XsRole.Value);

        internal static List<XP.TupleTypeElementContext> TupleTypeElements(XsOrigin o)
        {
            var elements = new List<XP.TupleTypeElementContext>();
            foreach (var element in o.Red<XS.TupleTypeSyntax>().Elements)
            {
                elements.Add(o.Context<XP.TupleTypeElementContext>(element));
            }
            return elements;
        }

        internal static (XP.DatatypeContext Type, XP.IdentifierNameContext Name) TupleTypeElementParts(XsOrigin o)
        {
            var e = o.Red<XS.TupleTypeElementSyntax>();
            return (o.Context<XP.DatatypeContext>(e.Type),
                o.Token(e.Identifier) != null ? o.Context<XP.IdentifierNameContext>(e.Identifier, XsRole.Name) : null);
        }

        #endregion
    }
}
