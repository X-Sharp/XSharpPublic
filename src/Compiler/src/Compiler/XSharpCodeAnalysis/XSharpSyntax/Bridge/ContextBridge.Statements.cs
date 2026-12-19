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

    /// <summary>The bridge for statements (XSharp.g4 statementBlock, statement, localdecl, condBlock, ...).</summary>
    internal sealed partial class ContextBridge
    {
        /// <summary>XSharp.g4 <c>eos: EOS+</c> (the new tree keeps one EOS token per end of statement).</summary>
        private XP.EosContext Eos(ParserRuleContext parent, XsGreenToken? eos)
        {
            var ctx = Enter<XP.EosContext>(parent);
            Match(ctx, eos);
            _lastEos = ctx;
            return Exit(ctx);
        }

        /// <summary>The last <c>eos</c> context built (for a stray EOS that ANTLR's <c>EOS+</c> takes into it).</summary>
        private XP.EosContext? _lastEos;

        /// <summary>
        /// A statement of the new tree that is only an end of statement (an <c>UdcStatement</c> without tokens: an empty line the
        /// preprocessor leaves, e.g. after TEXT ... ENDTEXT). ANTLR has no empty statement: <c>eos: EOS+</c> of the statement before takes
        /// the extra EOS, and every context that ended with the old EOS now ends with the new one.
        /// </summary>
        private bool StrayEos(StatementSyntax stmt)
        {
            if (stmt is not UdcStatementSyntax u || u.Tokens.Count > 0 || _lastEos == null || _pos == 0 || !ReferenceEquals(_lastEos.stop, _tokens[_pos - 1]))
            {
                return false;
            }
            var old = _lastEos.stop;
            var eos = Match(_lastEos, u.Eos);
            for (ParserRuleContext? c = _lastEos; c != null && ReferenceEquals(c.stop, old); c = c.Parent as ParserRuleContext)
            {
                c.stop = eos;
            }
            return true;
        }

        private XP.AssignoperatorContext AssignOperator(ParserRuleContext parent, XsGreenToken? op)
        {
            var ctx = Enter<XP.AssignoperatorContext>(parent);
            ctx.Op = Match(ctx, op);
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>statementBlock: (Stmts+=statement)*</c>.</summary>
        private XP.StatementBlockContext StatementBlock(ParserRuleContext parent, StatementBlockSyntax block)
        {
            var ctx = Origin(Enter<XP.StatementBlockContext>(parent), block, _pos);
            foreach (var stmt in block.Statements)
            {
                if (StrayEos(stmt))
                {
                    continue;
                }
                int at = _pos;
                var s = Child(Statement(ctx, stmt), stmt, at);
                ctx._statement = s;
                ctx._Stmts.Add(s);
            }
            return Exit(ctx);
        }

        /// <summary>The statements of a block, starting after <paramref name="skip"/> statements (a constructor chain).</summary>
        private XP.StatementBlockContext StatementBlock(ParserRuleContext parent, StatementBlockSyntax block, int skip)
        {
            var ctx = Enter<XP.StatementBlockContext>(parent);
            int i = 0;
            foreach (var stmt in block.Statements)
            {
                if (i++ < skip || StrayEos(stmt))
                {
                    continue;
                }
                var s = Statement(ctx, stmt);
                ctx._statement = s;
                ctx._Stmts.Add(s);
            }
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>statement</c>.</summary>
        private XP.StatementContext Statement(ParserRuleContext parent, StatementSyntax stmt)
        {
            System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack();
            switch (stmt)
            {
                case ExpressionStatementSyntax es when es.Expressions.Count == 1 && es.Expressions[0] is AssignmentExpressionSyntax da && da.Left is DeclarationExpressionSyntax de:
                    return Designation(parent, es, da, de);
                case ExpressionStatementSyntax es:
                    {
                        var ctx = Origin(Enter<XP.ExpressionStmtContext>(parent), es, _pos);
                        var exprs = es.Expressions;
                        for (int i = 0; i < exprs.Count; i++)
                        {
                            if (i > 0)
                            {
                                Match(ctx, exprs.GetSeparator(i - 1));
                            }
                            var e = ChildExpr(ctx, exprs[i]!);
                            ctx._expression = e;
                            ctx._Exprs.Add(e);
                        }
                        ctx.end = ChildEos(ctx, es.Eos);
                        return Exit(ctx);
                    }
                case LocalDeclarationStatementSyntax ld:
                    {
                        int at = _pos;
                        var ctx = Origin(Enter<XP.DeclarationStmtContext>(parent), ld, at);
                        ctx.Decl = Child(LocalDecl(ctx, ld), ld, at, XsRole.Declaration);
                        return Exit(ctx);
                    }
                case ReturnStatementSyntax r:
                    {
                        var ctx = Origin(Enter<XP.ReturnStmtContext>(parent), r, _pos);
                        ctx.R = Match(ctx, r.ReturnKeyword);
                        if (r.Expression is PredefinedTypeSyntax v && TypeOf(v.Keyword) == XSharpLexer.VOID)
                        {
                            ctx.Void = Match(ctx, v.Keyword);
                        }
                        else if (r.Expression is NameExpressionSyntax vn && TypeOf(vn.Identifier) == XSharpLexer.VOID)
                        {
                            ctx.Void = Match(ctx, vn.Identifier);
                        }
                        else if (r.Expression != null)
                        {
                            ctx.Expr = ChildExpr(ctx, r.Expression);
                        }
                        ctx.end = ChildEos(ctx, r.Eos);
                        return Exit(ctx);
                    }
                case QoutStatementSyntax q:
                    {
                        var ctx = Origin(Enter<XP.QoutStmtContext>(parent), q, _pos);
                        ctx.Q = Match(ctx, q.QuestionToken);
                        var exprs = q.Expressions;
                        for (int i = 0; i < exprs.Count; i++)
                        {
                            if (i > 0)
                            {
                                Match(ctx, exprs.GetSeparator(i - 1));
                            }
                            var e = ChildExpr(ctx, exprs[i]!);
                            ctx._expression = e;
                            ctx._Exprs.Add(e);
                        }
                        ctx.end = ChildEos(ctx, q.Eos);
                        return Exit(ctx);
                    }
                case IfStatementSyntax ifs:
                    return If(parent, ifs);
                case DoWhileStatementSyntax w:
                    {
                        var ctx = Origin(Enter<XP.WhileStmtContext>(parent), w, _pos);
                        MatchOpt(ctx, w.DoKeyword);
                        ctx.w = Match(ctx, w.WhileKeyword);
                        ctx.Expr = ChildExpr(ctx, w.Condition);
                        ctx.end = ChildEos(ctx, w.Eos);
                        ctx.StmtBlk = ChildBlock(ctx, w.Statements);
                        ctx.e = Match(ctx, w.End.EndKeyword);
                        MatchOpt(ctx, w.End.TrailingToken);
                        Eos(ctx, w.End.Eos);
                        return Exit(ctx);
                    }
                case ForStatementSyntax f:
                    return For(parent, f);
                case ForeachStatementSyntax fe:
                    {
                        var ctx = Origin(Enter<XP.ForeachStmtContext>(parent), fe, _pos);
                        if (Present(fe.ForeachKeyword))
                        {
                            ctx.f = Match(ctx, fe.ForeachKeyword);
                        }
                        else
                        {
                            ctx.f = Match(ctx, fe.ForKeyword);
                            Match(ctx, fe.EachKeyword);
                        }
                        ctx.a = MatchOpt(ctx, fe.AwaitKeyword);
                        ctx.V = MatchOpt(ctx, fe.VarKeyword);
                        // varidentifier: keyed by its identifier and its first token (the M of M.x, else the identifier)
                        int idAt = _pos;
                        ctx.Id = Child(Varidentifier(ctx, fe.MKeyword, fe.MDotToken, fe.Identifier), fe.Identifier!, idAt);
                        if (Present(fe.AsKeyword))
                        {
                            Match(ctx, fe.AsKeyword);
                            int typeAt = _pos;
                            ctx.Type = Child(Datatype(ctx, fe.Type!), fe.Type!, typeAt);
                        }
                        Match(ctx, fe.InKeyword);
                        ctx.Container = ChildExpr(ctx, fe.Container);
                        ctx.end = ChildEos(ctx, fe.Eos);
                        ctx.StmtBlk = ChildBlock(ctx, fe.Statements);
                        ctx.e = Match(ctx, fe.End.EndKeyword);
                        if (Present(fe.End.TrailingToken))
                        {
                            throw Gap("foreachStmt", "trailing token after NEXT");
                        }
                        Eos(ctx, fe.End.Eos);
                        return Exit(ctx);
                    }
                case DoCaseStatementSyntax dc:
                    return DoCase(parent, dc);
                case JumpStatementSyntax j:
                    {
                        var ctx = Origin(Enter<XP.JumpStmtContext>(parent), j, _pos);
                        ctx.Key = Match(ctx, j.Keyword);
                        if (j.Expression != null)
                        {
                            ctx.Expr = ChildExpr(ctx, j.Expression);
                        }
                        ctx.end = ChildEos(ctx, j.Eos);
                        return Exit(ctx);
                    }
                case ThrowStatementSyntax th:
                    {
                        var ctx = Origin(Enter<XP.JumpStmtContext>(parent), th, _pos);
                        ctx.Key = Match(ctx, th.ThrowKeyword);
                        if (th.Expression != null)
                        {
                            ctx.Expr = ChildExpr(ctx, th.Expression);
                        }
                        ctx.end = ChildEos(ctx, th.Eos);
                        return Exit(ctx);
                    }
                case SequenceStatementSyntax sq:
                    {
                        var ctx = Origin(Enter<XP.SeqStmtContext>(parent), sq, _pos);
                        Match(ctx, sq.BeginKeyword);
                        Match(ctx, sq.SequenceKeyword);
                        ctx.end = ChildEos(ctx, sq.Eos);
                        ctx.StmtBlk = ChildBlock(ctx, sq.Block);
                        if (sq.Recover != null)
                        {
                            var rc = sq.Recover;
                            // the recoverBlock starts after RECOVER, its node at RECOVER
                            int rcAt = _pos;
                            Match(ctx, rc.RecoverKeyword);
                            var rb = Child(Origin(Enter<XP.RecoverBlockContext>(ctx), rc, rcAt), rc, rcAt);
                            if (Present(rc.UsingKeyword))
                            {
                                Match(rb, rc.UsingKeyword);
                                int idAt = _pos;
                                rb.Id = Child(Varidentifier(rb, default, default, rc.Identifier), rc.Identifier!, idAt);
                            }
                            rb.end = ChildEos(rb, rc.Eos);
                            rb.StmtBlock = ChildBlock(rb, rc.Block);
                            ctx.RecoverBlock = Exit(rb);
                        }
                        if (sq.Finally != null)
                        {
                            ctx.F = Match(ctx, sq.Finally.FinallyKeyword);
                            Eos(ctx, sq.Finally.Eos);
                            ctx.FinBlock = ChildBlock(ctx, sq.Finally.Block);
                        }
                        ctx.e = Match(ctx, sq.End.EndKeyword);
                        MatchOpt(ctx, sq.End.TrailingToken);
                        Eos(ctx, sq.End.Eos);
                        return Exit(ctx);
                    }
                case TryStatementSyntax tr:
                    {
                        var ctx = Origin(Enter<XP.TryStmtContext>(parent), tr, _pos);
                        ctx.T = Match(ctx, tr.TryKeyword);
                        ctx.end = ChildEos(ctx, tr.Eos);
                        ctx.StmtBlk = ChildBlock(ctx, tr.Block);
                        foreach (var c in tr.Catches)
                        {
                            // the catchBlock starts after CATCH, its node at CATCH
                            int cAt = _pos;
                            Match(ctx, c.CatchKeyword);
                            var cb = Child(Origin(Enter<XP.CatchBlockContext>(ctx), c, cAt), c, cAt);
                            MatchOpt(cb, c.ToKeyword);
                            if (Present(c.Identifier))
                            {
                                int idAt = _pos;
                                cb.Id = Child(Varidentifier(cb, c.MKeyword, c.MDotToken, c.Identifier), c.Identifier!, idAt);
                            }
                            if (Present(c.AsKeyword))
                            {
                                Match(cb, c.AsKeyword);
                                int typeAt = _pos;
                                cb.Type = Child(Datatype(cb, c.Type!), c.Type!, typeAt);
                            }
                            if (Present(c.WhenKeyword))
                            {
                                cb.W = Match(cb, c.WhenKeyword);
                                cb.whenexpr = ChildExpr(cb, c.Filter!);
                            }
                            cb.end = ChildEos(cb, c.Eos);
                            cb.StmtBlk = ChildBlock(cb, c.Block);
                            Exit(cb);
                            ctx._catchBlock = cb;
                            ctx._CatchBlock.Add(cb);
                        }
                        if (tr.Finally != null)
                        {
                            ctx.F = Match(ctx, tr.Finally.FinallyKeyword);
                            Eos(ctx, tr.Finally.Eos);
                            ctx.FinBlock = ChildBlock(ctx, tr.Finally.Block);
                        }
                        ctx.e = Match(ctx, tr.End.EndKeyword);
                        MatchOpt(ctx, tr.End.TrailingToken);
                        Eos(ctx, tr.End.Eos);
                        return Exit(ctx);
                    }
                case RepeatStatementSyntax rp:
                    {
                        var ctx = Origin(Enter<XP.RepeatStmtContext>(parent), rp, _pos);
                        ctx.r = Match(ctx, rp.RepeatKeyword);
                        ctx.end = ChildEos(ctx, rp.Eos);
                        ctx.StmtBlk = ChildBlock(ctx, rp.Block);
                        Match(ctx, rp.UntilKeyword);
                        ctx.Expr = ChildExpr(ctx, rp.Condition);
                        Eos(ctx, rp.UntilEos);
                        return Exit(ctx);
                    }
                case BlockStatementSyntax bs:
                    return Block(parent, bs);
                case NopStatementSyntax nop:
                    {
                        var ctx = Origin(Enter<XP.NopStmtContext>(parent), nop, _pos);
                        Match(ctx, nop.NopKeyword);
                        MatchOpt(ctx, nop.OpenParenToken);
                        MatchOpt(ctx, nop.CloseParenToken);
                        ctx.end = ChildEos(ctx, nop.Eos);
                        return Exit(ctx);
                    }
                case MemvarDeclarationStatementSyntax mv:
                    {
                        int at = _pos;
                        var ctx = Origin(Enter<XP.MemvardeclStmtContext>(parent), mv, at);
                        var decl = Child(Origin(Enter<XP.MemvardeclContext>(ctx), mv, at), mv, at, XsRole.Declaration);
                        decl.T = Match(decl, mv.Keyword);
                        var vars = mv.Variables;
                        for (int i = 0; i < vars.Count; i++)
                        {
                            if (i > 0)
                            {
                                Match(decl, vars.GetSeparator(i - 1));
                            }
                            var m = Memvar(decl, vars[i]!, decl.T);
                            decl._memvar = m;
                            decl._Vars.Add(m);
                        }
                        decl.end = ChildEos(decl, mv.Eos);
                        ctx.Decl = Exit(decl);
                        return Exit(ctx);
                    }
                case SwitchStatementSyntax sw:
                    return Switch(parent, sw);
                case FoxLParametersStatementSyntax flp:
                    return FoxLParameters(parent, flp);
                case FoxMemvarDeclarationStatementSyntax fmv:
                    return FoxMemvarDecl(parent, fmv);
                case FoxDimensionStatementSyntax fdim:
                    return FoxDimension(parent, fdim);
                case FoxExpressionStatementSyntax fex:
                    return FoxExpressionStmt(parent, fex);
                case FoxTextOutStatementSyntax ftx:
                    return FoxTextOut(parent, ftx);
                case WithStatementSyntax w:
                    return With(parent, w);
                case DoStatementSyntax d:
                    return Do(parent, d);
                case LocalFunctionStatementSyntax lf:
                    return LocalFunction(parent, lf);
                case YieldStatementSyntax y:
                    return Yield(parent, y);
                case FieldStatementSyntax fs:
                    {
                        int at = _pos;
                        var ctx = Origin(Enter<XP.FieldStmtContext>(parent), fs, at);
                        var decl = Child(Origin(Enter<XP.FielddeclContext>(ctx), fs, at), fs, at, XsRole.Declaration);
                        Match(decl, fs.FieldKeyword);
                        var fields = fs.Fields;
                        for (int i = 0; i < fields.Count; i++)
                        {
                            if (i > 0)
                            {
                                Match(decl, fields.GetSeparator(i - 1));
                            }
                            var f = IdentifierName(decl, fields[i]!);
                            decl._identifierName = f;
                            decl._Fields.Add(f);
                        }
                        if (Present(fs.InKeyword))
                        {
                            Match(decl, fs.InKeyword);
                            decl.Alias = IdentifierName(decl, fs.Alias!);
                        }
                        decl.end = Eos(decl, fs.Eos);
                        ctx.Decl = Exit(decl);
                        return Exit(ctx);
                    }
                default:
                    throw Gap(stmt, "statement");
            }
        }

        /// <summary>
        /// XSharp.g4 <c>ifStmt: i=IF IfBlocks+=condBlock[$i] (e=ELSEIF IfBlocks+=condBlock[$e])* (el=ELSE eos ElseStmtBlk=statementBlock)?
        /// (e=END IF? | e=ENDIF) eos</c>.
        /// </summary>
        private XP.StatementContext If(ParserRuleContext parent, IfStatementSyntax ifs)
        {
            int at = _pos;
            var ctx = Origin(Enter<XP.IfStmtContext>(parent), ifs, at);
            ctx.i = Match(ctx, ifs.IfKeyword);
            var first = CondBlock(ctx, ctx.i, ifs.Condition, ifs.ThenKeyword, ifs.Eos, ifs.Statements);
            Child(Origin(first, ifs, at), ifs, at, XsRole.FirstCondBlock);
            ctx._condBlock = first;
            ctx._IfBlocks.Add(first);
            foreach (var ei in ifs.ElseIfClauses)
            {
                int clause = _pos;
                ctx.e = Match(ctx, ei.ElseIfKeyword);
                var cb = CondBlock(ctx, ctx.e, ei.Condition, ei.ThenKeyword, ei.Eos, ei.Statements);
                Child(Origin(cb, ei, clause), ei, clause);
                ctx._condBlock = cb;
                ctx._IfBlocks.Add(cb);
            }
            if (ifs.ElseClause != null)
            {
                ctx.el = Match(ctx, ifs.ElseClause.ElseKeyword);
                Eos(ctx, ifs.ElseClause.Eos);
                ctx.ElseStmtBlk = ChildBlock(ctx, ifs.ElseClause.Statements);
            }
            ctx.e = Match(ctx, ifs.End.EndKeyword);
            MatchOpt(ctx, ifs.End.TrailingToken);
            Eos(ctx, ifs.End.Eos);
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>condBlock[IToken st]: Cond=expression Then=THEN? end=eos StmtBlk=statementBlock</c>.</summary>
        private XP.CondBlockContext CondBlock(ParserRuleContext parent, IToken st, ExpressionSyntax cond, XsGreenToken? then, XsGreenToken? eos, StatementBlockSyntax block)
        {
            var ctx = Enter<XP.CondBlockContext>(parent);
            ctx.st = st;
            ctx.Cond = ChildExpr(ctx, cond);
            ctx.Then = MatchOpt(ctx, then);
            ctx.end = ChildEos(ctx, eos!);
            ctx.StmtBlk = ChildBlock(ctx, block);
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>caseStmt: DO CASE end=eos (c=CASE CaseBlocks+=condBlock[$c])* (oth=OTHERWISE end=eos OtherwiseStmtBlk=statementBlock)?
        /// (e=END CASE? | e=ENDCASE) eos</c>.
        /// </summary>
        private XP.StatementContext DoCase(ParserRuleContext parent, DoCaseStatementSyntax dc)
        {
            int at = _pos;
            var ctx = Origin(Enter<XP.CaseStmtContext>(parent), dc, at);
            Match(ctx, dc.DoKeyword);
            Match(ctx, dc.CaseKeyword);
            ctx.end = Eos(ctx, dc.Eos);
            foreach (var c in dc.CaseClauses)
            {
                int clause = _pos;
                ctx.c = Match(ctx, c.CaseKeyword);
                var cb = CondBlock(ctx, ctx.c, c.Condition, default, c.Eos, c.Statements);
                Child(Origin(cb, c, clause), c, clause);
                ctx._condBlock = cb;
                ctx._CaseBlocks.Add(cb);
            }
            if (dc.OtherwiseClause != null)
            {
                ctx.oth = Match(ctx, dc.OtherwiseClause.OtherwiseKeyword);
                ctx.end = Eos(ctx, dc.OtherwiseClause.Eos);
                ctx.OtherwiseStmtBlk = ChildBlock(ctx, dc.OtherwiseClause.Statements);
            }
            ctx.e = Match(ctx, dc.End.EndKeyword);
            MatchOpt(ctx, dc.End.TrailingToken);
            Eos(ctx, dc.End.Eos);
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>forStmt: f=FOR ( AssignExpr=expression | (LOCAL? ForDecl=IMPLIED | ForDecl=VAR) ForIter=identifier Op=assignoperator
        /// Expr=expression | ForDecl=LOCAL ForIter=identifier Op=assignoperator Expr=expression (AS Type=datatype)? ) Dir=(TO|UPTO|DOWNTO)
        /// FinalExpr=expression (STEP Step=expression)? end=eos StmtBlk=statementBlock (e=NEXT | e=ENDFOR) eos</c>. The plain form's
        /// <c>i := 1</c> is one assignment expression in ANTLR; the new tree keeps variable and initial value apart.
        /// </summary>
        private XP.StatementContext For(ParserRuleContext parent, ForStatementSyntax f)
        {
            int at = _pos;
            var ctx = Origin(Enter<XP.ForStmtContext>(parent), f, at);
            ctx.f = Match(ctx, f.ForKeyword);
            if (!Present(f.LocalKeyword) && !Present(f.VarKeyword) && TypeOf(f.AssignToken) == XSharpLexer.EQ)
            {
                // FOR i = 1: '=' is no assignment operator of the expression rule, so ANTLR reads a comparison
                var cmp = Enter<XP.BinaryExpressionContext>(ctx);
                cmp.Left = ChildExpr(cmp, f.Variable);
                cmp.Op = Match(cmp, f.AssignToken);
                cmp.Right = ChildExpr(cmp, f.InitialValue);
                ctx.AssignExpr = Child(Exit(cmp), f, at, XsRole.ForAssignment);
            }
            else if (!Present(f.LocalKeyword) && !Present(f.VarKeyword))
            {
                var asg = Enter<XP.AssignmentExpressionContext>(ctx);
                asg.Left = ChildExpr(asg, f.Variable);
                asg.Op = Match(asg, f.AssignToken);
                asg.Right = ChildExpr(asg, f.InitialValue);
                BareParent(asg, XsBareParent.Assignment);
                ctx.AssignExpr = Child(Exit(asg), f, at, XsRole.ForAssignment);
            }
            else
            {
                if (Present(f.LocalKeyword) && Present(f.VarKeyword))
                {
                    Match(ctx, f.LocalKeyword);
                    ctx.ForDecl = Match(ctx, f.VarKeyword);
                }
                else if (Present(f.VarKeyword))
                {
                    ctx.ForDecl = Match(ctx, f.VarKeyword);
                }
                else
                {
                    ctx.ForDecl = Match(ctx, f.LocalKeyword);
                }
                if (f.Variable is not NameExpressionSyntax iter)
                {
                    throw Gap("forStmt", "iteration variable " + f.Variable.Kind);
                }
                int iterAt = _pos;
                ctx.ForIter = Child(Identifier(ctx, iter.Identifier), iter.Identifier, iterAt);
                ctx.Op = AssignOperator(ctx, f.AssignToken);
                ctx.Expr = ChildExpr(ctx, f.InitialValue);
                if (Present(f.AsKeyword))
                {
                    Match(ctx, f.AsKeyword);
                    int typeAt = _pos;
                    ctx.Type = Child(Datatype(ctx, f.Type!), f.Type!, typeAt);
                }
            }
            ctx.Dir = Match(ctx, f.ToKeyword);
            ctx.FinalExpr = ChildExpr(ctx, f.FinalValue);
            if (Present(f.StepKeyword))
            {
                Match(ctx, f.StepKeyword);
                ctx.Step = ChildExpr(ctx, f.StepValue!);
            }
            ctx.end = ChildEos(ctx, f.Eos);
            ctx.StmtBlk = ChildBlock(ctx, f.Statements);
            ctx.e = Match(ctx, f.End.EndKeyword);
            if (Present(f.End.TrailingToken))
            {
                throw Gap("forStmt", "trailing token after NEXT");
            }
            Eos(ctx, f.End.Eos);
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>blockStmt</c>: BEGIN LOCK / USING / FIXED / SCOPE / CHECKED / UNCHECKED / UNSAFE.</summary>
        private XP.StatementContext Block(ParserRuleContext parent, BlockStatementSyntax bs)
        {
            var ctx = Origin(Enter<XP.BlockStmtContext>(parent), bs, _pos);
            Match(ctx, bs.BeginKeyword);
            int key = TypeOf(bs.Keyword);
            bool tokens = key == XSharpLexer.SCOPE || key == XSharpLexer.CHECKED || key == XSharpLexer.UNCHECKED || key == XSharpLexer.UNSAFE;
            if (tokens)
            {
                var bt = Enter<XP.BlockTokensContext>(ctx);
                bt.Token = Match(bt, bs.Keyword);
                ctx.Key1 = Exit(bt);
            }
            else
            {
                ctx.Key = Match(ctx, bs.Keyword);
                ctx.a = MatchOpt(ctx, bs.AwaitKeyword);
                if (bs.Declaration != null)
                {
                    int declAt = _pos;
                    ctx.VarDecl = Child(VariableDeclaration(ctx, bs.Declaration), bs.Declaration, declAt);
                }
                else if (bs.Expression != null)
                {
                    ctx.Expr = ChildExpr(ctx, bs.Expression);
                }
            }
            ctx.end = ChildEos(ctx, bs.Eos);
            ctx.StmtBlk = ChildBlock(ctx, bs.Block);
            ctx.e = Match(ctx, bs.End.EndKeyword);
            if (Present(bs.End.TrailingToken))
            {
                if (tokens)
                {
                    // the blockTokens after END: an error location of the parse error analysis
                    int keyAt = _pos;
                    var bt = Enter<XP.BlockTokensContext>(ctx);
                    bt.Token = Match(bt, bs.End.TrailingToken);
                    ctx.Key2 = Child(Exit(bt), bs.End.TrailingToken!, keyAt);
                }
                else
                {
                    Match(ctx, bs.End.TrailingToken);
                }
            }
            Eos(ctx, bs.End.Eos);
            return Exit(ctx);
        }

        /// <summary>
        /// A deconstruction, an assignment to a declaration expression in the new tree, a local declaration in ANTLR's:
        /// <c>( VAR | LOCAL? IMPLIED ) Designation=designationExpr Op=assignoperator Expression=expression end=eos #varLocalDesignation</c>
        /// (<c>designationExpr: LPAREN Ids+=varidentifier (COMMA Ids+=varidentifier)* RPAREN</c>) or <c>LOCAL DesignationType=designationTypeExpr
        /// Op=assignoperator Expression=expression end=eos #typeLocalDesignation</c> (<c>designationTypeExpr: LPAREN Locals+=localDesignation (COMMA ...)* RPAREN</c>,
        /// <c>localDesignation: Id=varidentifier AS Type=datatype</c>).
        /// </summary>
        private XP.StatementContext Designation(ParserRuleContext parent, ExpressionStatementSyntax es, AssignmentExpressionSyntax asg, DeclarationExpressionSyntax de)
        {
            // the statement, its localdecl and the designation all start at the first keyword: keyed by the expression statement
            // (with a role for the localdecl) and by the declaration expression
            int at = _pos;
            var stmt = Origin(Enter<XP.DeclarationStmtContext>(parent), es, at);
            bool typed = false;
            for (int i = 0; i < de.Variables.Count; i++)
            {
                typed |= Present(de.Variables[i]!.AsKeyword);
            }
            XP.LocaldeclContext decl;
            if (!typed)
            {
                var ctx = Origin(Enter<XP.VarLocalDesignationContext>(stmt), es, at);
                foreach (var k in de.Keywords)
                {
                    Match(ctx, k);
                }
                var d = Child(Origin(Enter<XP.DesignationExprContext>(ctx), de, at), de, at);
                Match(d, de.OpenParenToken);
                for (int i = 0; i < de.Variables.Count; i++)
                {
                    if (i > 0)
                    {
                        Match(d, de.Variables.GetSeparator(i - 1));
                    }
                    var v = de.Variables[i];
                    int idAt = _pos;
                    var id = Child(Varidentifier(d, v!.MKeyword, v.MDotToken, v.Identifier), v.Identifier, idAt);
                    d._varidentifier = id;
                    d._Ids.Add(id);
                }
                Match(d, de.CloseParenToken);
                ctx.Designation = Exit(d);
                ctx.Op = AssignOperator(ctx, asg.OperatorToken);
                ctx.Expression = ChildExpr(ctx, asg.Right);
                ctx.end = ChildEos(ctx, es.Eos);
                decl = Exit(ctx);
            }
            else
            {
                var ctx = Origin(Enter<XP.TypeLocalDesignationContext>(stmt), es, at);
                foreach (var k in de.Keywords)
                {
                    Match(ctx, k);
                }
                var d = Child(Origin(Enter<XP.DesignationTypeExprContext>(ctx), de, at), de, at);
                Match(d, de.OpenParenToken);
                for (int i = 0; i < de.Variables.Count; i++)
                {
                    if (i > 0)
                    {
                        Match(d, de.Variables.GetSeparator(i - 1));
                    }
                    var v = de.Variables[i];
                    int vAt = _pos;
                    var ld = Child(Origin(Enter<XP.LocalDesignationContext>(d), v!, vAt), v!, vAt);
                    ld.Id = Child(Varidentifier(ld, v!.MKeyword, v.MDotToken, v.Identifier), v.Identifier, vAt);
                    Match(ld, v.AsKeyword);
                    int typeAt = _pos;
                    ld.Type = Child(Datatype(ld, v.Type!), v.Type!, typeAt);
                    Exit(ld);
                    d._localDesignation = ld;
                    d._Locals.Add(ld);
                }
                Match(d, de.CloseParenToken);
                ctx.DesignationType = Exit(d);
                ctx.Op = AssignOperator(ctx, asg.OperatorToken);
                ctx.Expression = ChildExpr(ctx, asg.Right);
                ctx.end = ChildEos(ctx, es.Eos);
                decl = Exit(ctx);
            }
            stmt.Decl = Child(decl, es, at, XsRole.Declaration);
            return Exit(stmt);
        }

        // ---------------------------------------------------------------- locals

        /// <summary>XSharp.g4 <c>localdecl</c>: commonLocalDecl (LOCAL / STATIC LOCAL / STATIC) or varLocalDecl (VAR / LOCAL IMPLIED / ...).</summary>
        private XP.LocaldeclContext LocalDecl(ParserRuleContext parent, LocalDeclarationStatementSyntax ld)
        {
            bool implied = false;
            foreach (var k in ld.Keywords)
            {
                implied |= TypeOf(k) == XSharpLexer.VAR || TypeOf(k) == XSharpLexer.IMPLIED;
            }
            var decls = ld.Declarators;
            if (!implied)
            {
                if (Present(ld.UsingKeyword))
                {
                    throw Gap("localdecl", "USING without VAR/IMPLIED");
                }
                var ctx = Origin(Enter<XP.CommonLocalDeclContext>(parent), ld, _pos);
                foreach (var k in ld.Keywords)
                {
                    var t = Match(ctx, k);
                    if (TypeOf(k) == XSharpLexer.STATIC)
                    {
                        ctx.Static = t;
                    }
                }
                for (int i = 0; i < decls.Count; i++)
                {
                    if (i > 0)
                    {
                        Match(ctx, decls.GetSeparator(i - 1));
                    }
                    int lvAt = _pos;
                    var lv = Child(Localvar(ctx, decls[i]!), decls[i]!, lvAt);
                    ctx._localvar = lv;
                    ctx._LocalVars.Add(lv);
                }
                ctx.end = ChildEos(ctx, ld.Eos);
                return Exit(ctx);
            }
            else
            {
                var ctx = Origin(Enter<XP.VarLocalDeclContext>(parent), ld, _pos);
                if (Present(ld.UsingKeyword))
                {
                    ctx.Using = Match(ctx, ld.UsingKeyword);
                }
                foreach (var k in ld.Keywords)
                {
                    var t = Match(ctx, k);
                    if (TypeOf(k) == XSharpLexer.STATIC)
                    {
                        ctx.Static = t;
                    }
                }
                for (int i = 0; i < decls.Count; i++)
                {
                    if (i > 0)
                    {
                        Match(ctx, decls.GetSeparator(i - 1));
                    }
                    var d = decls[i];
                    int ivAt = _pos;
                    var iv = Child(Origin(Enter<XP.ImpliedvarContext>(ctx), d!, ivAt), d!, ivAt);
                    foreach (var mod in d!.Modifiers)
                    {
                        if (TypeOf(mod) != XSharpLexer.CONST)
                        {
                            throw Gap("impliedvar", "modifier " + mod?.Text);
                        }
                        iv.Const = Match(iv, mod);
                    }
                    int idAt = _pos;
                    iv.Id = Child(Varidentifier(iv, d.MKeyword, d.MDotToken, d.Identifier), d.Identifier, idAt);
                    iv.Op = AssignOperator(iv, d.AssignToken);
                    iv.Expression = ChildExpr(iv, d.Initializer!);
                    if (Present(d.AsKeyword) || Present(d.OpenBracketToken))
                    {
                        throw Gap("impliedvar", "type or dimension");
                    }
                    Exit(iv);
                    ctx._impliedvar = iv;
                    ctx._ImpliedVars.Add(iv);
                }
                ctx.end = ChildEos(ctx, ld.Eos);
                return Exit(ctx);
            }
        }

        /// <summary>
        /// XSharp.g4 <c>localvar: (Const=CONST)? (Dim=DIM)? Id=varidentifier (LBRKT ArraySub=arraysub RBRKT)? (Op=assignoperator
        /// Expression=expression)? (As=(AS | IS) DataType=datatype foxclasslib?)?</c>.
        /// </summary>
        private XP.LocalvarContext Localvar(ParserRuleContext parent, VariableDeclaratorSyntax d)
        {
            var ctx = Enter<XP.LocalvarContext>(parent);
            foreach (var mod in d.Modifiers)
            {
                var t = Match(ctx, mod);
                if (TypeOf(mod) == XSharpLexer.CONST)
                {
                    ctx.Const = t;
                }
                else if (TypeOf(mod) == XSharpLexer.DIM)
                {
                    ctx.Dim = t;
                }
                else
                {
                    throw Gap("localvar", "modifier " + mod?.Text);
                }
            }
            ctx.Id = Varidentifier(ctx, d.MKeyword, d.MDotToken, d.Identifier);
            if (Present(d.OpenBracketToken))
            {
                if (TypeOf(d.OpenBracketToken) != XSharpLexer.LBRKT && !IsFox)
                {
                    throw Gap("localvar", "parenthesized dimension outside FoxPro");
                }
                Match(ctx, d.OpenBracketToken);
                ctx.ArraySub = Arraysub(ctx, d.Dimensions);
                Match(ctx, d.CloseBracketToken);
            }
            if (Present(d.AssignToken))
            {
                ctx.Op = AssignOperator(ctx, d.AssignToken);
                ctx.Expression = Expr(ctx, d.Initializer!);
            }
            if (Present(d.AsKeyword))
            {
                ctx.As = Match(ctx, d.AsKeyword);
                ctx.DataType = Datatype(ctx, d.Type!);
            }
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>arraysub: ArrayIndex+=expression (RBRKT LBRKT ArrayIndex+=expression)+ | ArrayIndex+=expression (COMMA
        /// ArrayIndex+=expression)+ | ArrayIndex+=expression</c>.
        /// </summary>
        private XP.ArraysubContext Arraysub(ParserRuleContext parent, CoreSyntax.SeparatedSyntaxList<ArgumentSyntax> dims)
        {
            var ctx = Enter<XP.ArraysubContext>(parent);
            if (dims.Node != null)
            {
                Origin(ctx, dims.Node, _pos);
            }
            for (int i = 0; i < dims.Count; i++)
            {
                if (i > 0)
                {
                    var sep = dims.GetSeparator(i - 1);
                    if (sep != null && IsMergedAtCursor(sep))
                    {
                        // x][y: RBRKT LBRKT (one merged token in the new tree)
                        MatchPairFirst(ctx, sep);
                        MatchPairSecond(ctx);
                    }
                    else
                    {
                        Match(ctx, sep);
                    }
                }
                if (dims[i]!.Expression == null)
                {
                    throw Gap("arraysub", "empty dimension");
                }
                var e = ChildExpr(ctx, dims[i]!.Expression!);
                ctx._expression = e;
                ctx._ArrayIndex.Add(e);
            }
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>memvar[IToken T]: (Amp=AMP)? Id=varidentifierName (LBRKT ArraySub=arraysub RBRKT)? (Op=assignoperator Expression=expression)?</c>.</summary>
        private XP.MemvarContext Memvar(ParserRuleContext parent, MemvarDeclaratorSyntax d, IToken t)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.MemvarContext>(parent), d, at), d, at);
            ctx.T = t;
            ctx.Amp = MatchOpt(ctx, d.AmpToken);
            ctx.Id = VaridentifierName(ctx, default, default, d.Identifier);
            if (Present(d.OpenBracketToken))
            {
                // the dimensions have no node of their own: keyed by the bracket
                int subAt = _pos;
                Match(ctx, d.OpenBracketToken);
                ctx.ArraySub = Child(Arraysub(ctx, d.Dimensions), d.OpenBracketToken!, subAt);
                Match(ctx, d.CloseBracketToken);
            }
            if (Present(d.AssignToken))
            {
                ctx.Op = AssignOperator(ctx, d.AssignToken);
                ctx.Expression = ChildExpr(ctx, d.Initializer!);
            }
            return Exit(ctx);
        }
    }
}
