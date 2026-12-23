//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using LanguageService.SyntaxTree.Tree;
using XSharp.Syntax.Bridge;
using XSharp.Syntax.Shared;
using Xunit;
using XP = LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The link from a bridged context to the new tree's node (<see cref="XsOrigin"/>) that the tree transformation lowers the
    /// statements from: a child's context is found by its node and its first token, also where two occurrences are equal.
    /// </summary>
    public class XsOriginTests
    {
        private static XSharpParserRuleContext Bridge(string source, string dialect = "VO", params string[] options)
        {
            var fe = FrontEnd.Run(source, "origin.prg", LexParity.OptionsFor(dialect, options, noStdDef: false));
            Assert.False(fe.NewError);
            var bridged = CompilerBridge.TryParse(fe.Tokens, fe.Options, new List<PragmaOption>(), out var reason, out _);
            Assert.True(bridged != null, reason);
            return bridged!;
        }

        private static IEnumerable<T> All<T>(IParseTree tree) where T : ParserRuleContext
        {
            if (tree is T t)
            {
                yield return t;
            }
            for (int i = 0; i < tree.ChildCount; i++)
            {
                foreach (var c in All<T>(tree.GetChild(i)))
                {
                    yield return c;
                }
            }
        }

        [Fact]
        public void For_PlainAssignment()
        {
            // FOR i := 1 TO 1 STEP 1: three equal expressions, three contexts
            var ctx = All<XP.ForStmtContext>(Bridge("FUNCTION F() AS VOID\r\nLOCAL i AS INT\r\nFOR i := 1 TO 1 STEP 1\r\nNEXT\r\n")).Single();
            var o = ctx.XsOrigin!;
            Assert.NotNull(o);
            var f = o.Red<ForStatementSyntax>();
            var assign = (XP.AssignmentExpressionContext)ctx.AssignExpr;
            Assert.Same(assign, o.Own<XP.ExpressionContext>(XsRole.ForAssignment));
            Assert.Same(assign.Left, o.Context<XP.ExpressionContext>(f.Variable));
            Assert.Same(assign.Right, o.Context<XP.ExpressionContext>(f.InitialValue));
            Assert.Same(ctx.FinalExpr, o.Context<XP.ExpressionContext>(f.FinalValue));
            Assert.NotSame(assign.Right, ctx.FinalExpr);
            Assert.Same(ctx.StmtBlk, o.Context<XP.StatementBlockContext>(f.Statements));
            Assert.Same(ctx.end, o.Context<XP.EosContext>(f.Eos));
            Assert.Same(ctx.f, o.Token(f.ForKeyword));
            Assert.Same(ctx.Dir, o.Token(f.ToKeyword));
            Assert.Same(ctx.Step, o.Context<XP.ExpressionContext>(f.StepValue!));
            Assert.NotSame(ctx.Step, ctx.FinalExpr);
        }

        [Fact]
        public void For_Declaration_IteratorAndType()
        {
            var ctx = All<XP.ForStmtContext>(Bridge("FUNCTION F() AS VOID\r\nFOR LOCAL i := 1 AS INT TO 10 STEP 2\r\nNEXT\r\n")).Single();
            var o = ctx.XsOrigin!;
            var f = o.Red<ForStatementSyntax>();
            Assert.Same(ctx.ForIter, o.Context<XP.IdentifierContext>(((NameExpressionSyntax)f.Variable).Identifier));
            Assert.Same(ctx.Expr, o.Context<XP.ExpressionContext>(f.InitialValue));
            Assert.Same(ctx.Type, o.Context<XP.DatatypeContext>(f.Type!));
            Assert.Same(ctx.Step, o.Context<XP.ExpressionContext>(f.StepValue!));
        }

        [Fact]
        public void If_BlocksAndEmptyStatementBlocks()
        {
            // the first IF block has no node of its own; the empty IF and ELSE blocks are two contexts, each found by the token
            // after it
            var ctx = All<XP.IfStmtContext>(Bridge("FUNCTION F(x AS INT) AS VOID\r\nIF x > 1\r\nELSEIF x > 1\r\n? x\r\nELSE\r\nENDIF\r\n")).Single();
            var o = ctx.XsOrigin!;
            var ifs = o.Red<IfStatementSyntax>();
            Assert.NotSame(ctx._IfBlocks[0].StmtBlk, ctx.ElseStmtBlk);
            Assert.Same(ctx._IfBlocks[0], o.Own<XP.CondBlockContext>(XsRole.FirstCondBlock));
            Assert.Same(ctx._IfBlocks[1], o.Context<XP.CondBlockContext>(ifs.ElseIfClauses[0]));
            Assert.Same(ctx._IfBlocks[0].Cond, o.Context<XP.ExpressionContext>(ifs.Condition));
            Assert.Same(ctx._IfBlocks[0].StmtBlk, o.Context<XP.StatementBlockContext>(ifs.Statements));
            Assert.Empty(ctx._IfBlocks[0].StmtBlk._Stmts);
            Assert.Same(ctx.ElseStmtBlk, o.Context<XP.StatementBlockContext>(ifs.ElseClause!.Statements));
            Assert.Empty(ctx.ElseStmtBlk._Stmts);
            Assert.NotNull(ctx._IfBlocks[0].XsOrigin);
            Assert.NotNull(ctx._IfBlocks[1].XsOrigin);
        }

        [Fact]
        public void Foreach_MDotIdentifier()
        {
            // varidentifier M.x (FoxPro): keyed by the identifier, starting at M
            var ctx = All<XP.ForeachStmtContext>(Bridge("FUNCTION F(a AS ARRAY) AS VOID\r\nFOREACH M.x IN a\r\nNEXT\r\n", "FoxPro")).Single();
            var o = ctx.XsOrigin!;
            var fe = o.Red<ForeachStatementSyntax>();
            Assert.Same(ctx.Id, o.Context<XP.VaridentifierContext>(fe.Identifier, fe.MKeyword));
            Assert.Same(ctx.Container, o.Context<XP.ExpressionContext>(fe.Container));
        }

        [Fact]
        public void Qout_EqualExpressions()
        {
            // ? 1, 1: two equal expressions, two contexts
            var ctx = All<XP.QoutStmtContext>(Bridge("FUNCTION F() AS VOID\r\n? 1, 1\r\n")).Single();
            var o = ctx.XsOrigin!;
            var q = o.Red<QoutStatementSyntax>();
            Assert.Same(ctx._Exprs[0], o.Context<XP.ExpressionContext>(q.Expressions[0]!));
            Assert.Same(ctx._Exprs[1], o.Context<XP.ExpressionContext>(q.Expressions[1]!));
            Assert.NotSame(ctx._Exprs[0], ctx._Exprs[1]);
            Assert.Same(ctx.Q, o.Token(q.QuestionToken));
            Assert.Same(ctx.end, o.Context<XP.EosContext>(q.Eos));
        }

        [Fact]
        public void ExpressionStmt_Expressions()
        {
            var ctx = All<XP.ExpressionStmtContext>(Bridge("FUNCTION F(n AS INT) AS VOID\r\nn := 1, n += 1\r\n")).Single();
            var o = ctx.XsOrigin!;
            var es = o.Red<ExpressionStatementSyntax>();
            Assert.Equal(2, es.Expressions.Count);
            Assert.Same(ctx._Exprs[0], o.Context<XP.ExpressionContext>(es.Expressions[0]!));
            Assert.Same(ctx._Exprs[1], o.Context<XP.ExpressionContext>(es.Expressions[1]!));
        }

        [Fact]
        public void Return_VoidAndExpression()
        {
            // RETURN VOID: VOID is an expression node in the new tree, a token of the statement in ANTLR's
            var ctxs = All<XP.ReturnStmtContext>(Bridge("FUNCTION F() AS INT\r\nRETURN VOID\r\nFUNCTION G() AS INT\r\nRETURN 1\r\n")).ToList();
            var o = ctxs[0].XsOrigin!;
            var r = o.Red<ReturnStatementSyntax>();
            Assert.NotNull(ctxs[0].Void);
            Assert.Null(ctxs[0].Expr);
            Assert.Same(ctxs[0].R, o.Token(r.ReturnKeyword));
            Assert.Same(ctxs[0].Void, o.Token(r.Expression is PredefinedTypeSyntax v ? v.Keyword : ((NameExpressionSyntax)r.Expression!).Identifier));
            var o1 = ctxs[1].XsOrigin!;
            Assert.Same(ctxs[1].Expr, o1.Context<XP.ExpressionContext>(o1.Red<ReturnStatementSyntax>().Expression!));
        }

        [Fact]
        public void Jump_AndThrow()
        {
            var ctxs = All<XP.JumpStmtContext>(Bridge("FUNCTION F() AS VOID\r\nBREAK 1\r\nTHROW Exception{}\r\n")).ToList();
            var j = ctxs[0].XsOrigin!.Red<JumpStatementSyntax>();
            Assert.Same(ctxs[0].Key, ctxs[0].XsOrigin!.Token(j.Keyword));
            Assert.Same(ctxs[0].Expr, ctxs[0].XsOrigin!.Context<XP.ExpressionContext>(j.Expression!));
            var t = ctxs[1].XsOrigin!.Red<ThrowStatementSyntax>();
            Assert.Same(ctxs[1].Key, ctxs[1].XsOrigin!.Token(t.ThrowKeyword));
            Assert.Same(ctxs[1].Expr, ctxs[1].XsOrigin!.Context<XP.ExpressionContext>(t.Expression!));
        }

        [Fact]
        public void Do_IdentifierAndArguments()
        {
            // the argument list is keyed by the DO statement: after WITH it may be empty
            var ctxs = All<XP.DoStmtContext>(Bridge("FUNCTION F(n) AS VOID\r\nDO Foo WITH n, 2\r\nDO &n\r\nDO Foo WITH\r\n")).ToList();
            var o = ctxs[0].XsOrigin!;
            var d = o.Red<DoStatementSyntax>();
            Assert.Same(ctxs[0].Id, o.Context<XP.VaridentifierNameContext>(d.Identifier, d.Identifier));
            Assert.Same(ctxs[0].ArgList, o.Own<XP.ArgumentListContext>(XsRole.DoArguments));
            var o1 = ctxs[1].XsOrigin!;
            Assert.Same(ctxs[1].Amp, o1.Token(o1.Red<DoStatementSyntax>().AmpToken));
            Assert.NotNull(ctxs[2].ArgList);
            Assert.Same(ctxs[2].ArgList, ctxs[2].XsOrigin!.Own<XP.ArgumentListContext>(XsRole.DoArguments));
        }

        [Fact]
        public void Yield_ReturnAndExit()
        {
            var ctxs = All<XP.YieldStmtContext>(Bridge("FUNCTION F() AS System.Collections.Generic.IEnumerable<INT>\r\nYIELD RETURN 1\r\nYIELD EXIT\r\n")).ToList();
            var y = ctxs[0].XsOrigin!.Red<YieldStatementSyntax>();
            Assert.Same(ctxs[0].R, ctxs[0].XsOrigin!.Token(y.ReturnKeyword));
            Assert.Same(ctxs[0].Expr, ctxs[0].XsOrigin!.Context<XP.ExpressionContext>(y.Expression!));
            var y1 = ctxs[1].XsOrigin!.Red<YieldStatementSyntax>();
            Assert.Null(ctxs[1].XsOrigin!.Token(y1.ReturnKeyword));
            Assert.Same(ctxs[1].Break, ctxs[1].XsOrigin!.Token(y1.BreakKeyword));
        }

        [Fact]
        public void Nop_Eos()
        {
            var ctxs = All<XP.NopStmtContext>(Bridge("FUNCTION F() AS VOID\r\nNOP\r\nNOP()\r\n")).ToList();
            Assert.Equal(2, ctxs.Count);
            foreach (var ctx in ctxs)
            {
                Assert.Same(ctx.end, ctx.XsOrigin!.Context<XP.EosContext>(ctx.XsOrigin!.Red<NopStatementSyntax>().Eos));
            }
        }

        [Fact]
        public void StatementBlock_EqualStatements()
        {
            // n := 1 twice: two equal statements, two contexts, in the order of the block
            var fn = Bridge("FUNCTION F(n AS INT) AS VOID\r\nn := 1\r\nn := 1\r\n");
            var ctx = All<XP.StatementBlockContext>(fn).First(b => b._Stmts.Count == 2);
            var o = ctx.XsOrigin!;
            var b = o.Red<StatementBlockSyntax>();
            Assert.Equal(2, b.Statements.Count);
            Assert.Same(ctx._Stmts[0], o.Context<XP.StatementContext>(b.Statements[0]));
            Assert.Same(ctx._Stmts[1], o.Context<XP.StatementContext>(b.Statements[1]));
            Assert.NotSame(ctx._Stmts[0], ctx._Stmts[1]);
        }

        [Fact]
        public void Try_CatchesAndFinally()
        {
            var ctx = All<XP.TryStmtContext>(Bridge(
                "FUNCTION F() AS VOID\r\nTRY\r\n? 1\r\nCATCH e AS System.Exception WHEN e != NULL\r\n? 2\r\nCATCH\r\nFINALLY\r\n? 3\r\nEND TRY\r\n")).Single();
            var o = ctx.XsOrigin!;
            var tr = o.Red<TryStatementSyntax>();
            Assert.Same(ctx.StmtBlk, o.Context<XP.StatementBlockContext>(tr.Block));
            Assert.Same(ctx.end, o.Context<XP.EosContext>(tr.Eos));
            Assert.Same(ctx._CatchBlock[0], o.Context<XP.CatchBlockContext>(tr.Catches[0]));
            Assert.Same(ctx._CatchBlock[1], o.Context<XP.CatchBlockContext>(tr.Catches[1]));
            Assert.Same(ctx.FinBlock, o.Context<XP.StatementBlockContext>(tr.Finally!.Block));
            Assert.Same(ctx.F, o.Token(tr.Finally.FinallyKeyword));
            var cb = ctx._CatchBlock[0];
            var c = cb.XsOrigin!.Red<CatchClauseSyntax>();
            Assert.Same(cb.Id, cb.XsOrigin!.Context<XP.VaridentifierContext>(c.Identifier, c.Identifier));
            Assert.Same(cb.Type, cb.XsOrigin!.Context<XP.DatatypeContext>(c.Type!));
            Assert.Same(cb.whenexpr, cb.XsOrigin!.Context<XP.ExpressionContext>(c.Filter!));
            Assert.Same(cb.W, cb.XsOrigin!.Token(c.WhenKeyword));
            Assert.Empty(ctx._CatchBlock[1].StmtBlk._Stmts);
        }

        [Fact]
        public void Sequence_RecoverUsing()
        {
            var ctx = All<XP.SeqStmtContext>(Bridge(
                "FUNCTION F() AS VOID\r\nLOCAL u AS USUAL\r\nBEGIN SEQUENCE\r\n? 1\r\nRECOVER USING u\r\n? u\r\nFINALLY\r\n? 2\r\nEND SEQUENCE\r\n")).Single();
            var o = ctx.XsOrigin!;
            var sq = o.Red<SequenceStatementSyntax>();
            Assert.Same(ctx.StmtBlk, o.Context<XP.StatementBlockContext>(sq.Block));
            Assert.Same(ctx.RecoverBlock, o.Context<XP.RecoverBlockContext>(sq.Recover!));
            Assert.Same(ctx.FinBlock, o.Context<XP.StatementBlockContext>(sq.Finally!.Block));
            var rb = ctx.RecoverBlock;
            var rc = rb.XsOrigin!.Red<RecoverClauseSyntax>();
            Assert.Same(rb.Id, rb.XsOrigin!.Context<XP.VaridentifierContext>(rc.Identifier, rc.Identifier));
            Assert.Same(rb.StmtBlock, rb.XsOrigin!.Context<XP.StatementBlockContext>(rc.Block));
            Assert.Same(rb.end, rb.XsOrigin!.Context<XP.EosContext>(rc.Eos));
        }

        [Fact]
        public void Switch_Sections()
        {
            var ctx = All<XP.SwitchStmtContext>(Bridge(
                "FUNCTION F(o AS OBJECT) AS VOID\r\nSWITCH o\r\nCASE 1\r\nCASE 1 WHEN TRUE\r\n? 1\r\nCASE s AS STRING\r\n? s\r\nOTHERWISE\r\nEND SWITCH\r\n")).Single();
            var o = ctx.XsOrigin!;
            var sw = o.Red<SwitchStatementSyntax>();
            Assert.Same(ctx.Expr, o.Context<XP.ExpressionContext>(sw.Expression));
            Assert.Equal(4, sw.Sections.Count);
            for (int i = 0; i < 4; i++)
            {
                Assert.Same(ctx._SwitchBlock[i], o.Context<XP.SwitchBlockContext>(sw.Sections[i]));
            }
            // CASE 1 twice: two equal constants, two contexts
            var s0 = ctx._SwitchBlock[0];
            var s1 = ctx._SwitchBlock[1];
            Assert.Same(s0.Const, s0.XsOrigin!.Context<XP.ExpressionContext>(s0.XsOrigin!.Red<SwitchSectionSyntax>().Value!));
            Assert.Same(s1.Const, s1.XsOrigin!.Context<XP.ExpressionContext>(s1.XsOrigin!.Red<SwitchSectionSyntax>().Value!));
            Assert.NotSame(s0.Const, s1.Const);
            Assert.Same(s1.whenexpr, s1.XsOrigin!.Context<XP.ExpressionContext>(s1.XsOrigin!.Red<SwitchSectionSyntax>().Filter!));
            var s2 = ctx._SwitchBlock[2];
            var t = s2.XsOrigin!.Red<SwitchSectionSyntax>();
            Assert.Same(s2.Id, s2.XsOrigin!.Context<XP.VaridentifierContext>(t.Identifier, t.Identifier));
            Assert.Same(s2.DataType, s2.XsOrigin!.Context<XP.DatatypeContext>(t.Type!));
        }

        [Fact]
        public void With_AsType()
        {
            var ctx = All<XP.WithBlockContext>(Bridge("FUNCTION F(o AS OBJECT) AS VOID\r\nWITH o AS System.Text.StringBuilder\r\n? :Length\r\nEND WITH\r\n")).Single();
            var o = ctx.XsOrigin!;
            var w = o.Red<WithStatementSyntax>();
            Assert.Same(ctx.Expr, o.Context<XP.ExpressionContext>(w.Expression));
            Assert.Same(ctx.DataType, o.Context<XP.DatatypeContext>(w.Type!));
            Assert.Same(ctx.StmtBlk, o.Context<XP.StatementBlockContext>(w.Block));
        }

        [Fact]
        public void Block_KeysAndChildren()
        {
            var ctxs = All<XP.BlockStmtContext>(Bridge(
                "FUNCTION F(o AS OBJECT) AS VOID\r\nBEGIN SCOPE\r\nEND SCOPE\r\nBEGIN LOCK o\r\nEND LOCK\r\nBEGIN USING VAR d := System.IO.MemoryStream{}\r\nEND USING\r\n")).ToList();
            var scope = ctxs[0];
            var bs = scope.XsOrigin!.Red<BlockStatementSyntax>();
            Assert.Same(scope.Key1.Token, scope.XsOrigin!.Token(bs.Keyword));
            Assert.Same(scope.Key2, scope.XsOrigin!.Context<XP.BlockTokensContext>(bs.End.TrailingToken));
            var lck = ctxs[1];
            Assert.Same(lck.Expr, lck.XsOrigin!.Context<XP.ExpressionContext>(lck.XsOrigin!.Red<BlockStatementSyntax>().Expression!));
            var use = ctxs[2];
            Assert.Same(use.VarDecl, use.XsOrigin!.Context<XP.VariableDeclarationContext>(use.XsOrigin!.Red<BlockStatementSyntax>().Declaration!));
            Assert.Same(use.StmtBlk, use.XsOrigin!.Context<XP.StatementBlockContext>(use.XsOrigin!.Red<BlockStatementSyntax>().Block));
        }

        [Fact]
        public void Local_EqualDeclarators()
        {
            // a := 1 twice: two equal declarators, two localvar contexts
            var stmt = All<XP.DeclarationStmtContext>(Bridge("FUNCTION F() AS VOID\r\nLOCAL a := 1, a := 1 AS INT\r\n")).Single();
            var decl = (XP.CommonLocalDeclContext)stmt.Decl;
            Assert.Same(decl, stmt.XsOrigin!.Own<XP.LocaldeclContext>(XsRole.Declaration));
            var o = decl.XsOrigin!;
            var ld = o.Red<LocalDeclarationStatementSyntax>();
            Assert.Equal(2, ld.Declarators.Count);
            Assert.Same(decl._LocalVars[0], o.Context<XP.LocalvarContext>(ld.Declarators[0]!));
            Assert.Same(decl._LocalVars[1], o.Context<XP.LocalvarContext>(ld.Declarators[1]!));
            Assert.NotSame(decl._LocalVars[0], decl._LocalVars[1]);
            Assert.Same(decl.end, o.Context<XP.EosContext>(ld.Eos));
        }

        [Fact]
        public void Var_ImpliedvarsAndUsing()
        {
            var ctxs = All<XP.VarLocalDeclContext>(Bridge(
                "FUNCTION F() AS VOID\r\nVAR x := 1, y := 1\r\nUSING VAR m := System.IO.MemoryStream{}\r\n")).ToList();
            var v = ctxs[0];
            var o = v.XsOrigin!;
            var ld = o.Red<LocalDeclarationStatementSyntax>();
            for (int i = 0; i < 2; i++)
            {
                var iv = v._ImpliedVars[i];
                Assert.Same(iv, o.Context<XP.ImpliedvarContext>(ld.Declarators[i]!));
                var d = iv.XsOrigin!.Red<VariableDeclaratorSyntax>();
                Assert.Same(iv.Id, iv.XsOrigin!.Context<XP.VaridentifierContext>(d.Identifier, d.Identifier));
                Assert.Same(iv.Expression, iv.XsOrigin!.Context<XP.ExpressionContext>(d.Initializer!));
            }
            Assert.NotSame(v._ImpliedVars[0].Expression, v._ImpliedVars[1].Expression);
            var u = ctxs[1];
            Assert.Same(u.Using, u.XsOrigin!.Token(u.XsOrigin!.Red<LocalDeclarationStatementSyntax>().UsingKeyword));
        }

        [Fact]
        public void Designation_VarAndTyped()
        {
            var stmts = All<XP.DeclarationStmtContext>(Bridge(
                "FUNCTION F() AS VOID\r\nVAR (a, b) := (1, 2)\r\nLOCAL (c AS INT, d AS STRING) := (3, \"x\")\r\n")).ToList();
            var vd = (XP.VarLocalDesignationContext)stmts[0].Decl;
            Assert.Same(vd, stmts[0].XsOrigin!.Own<XP.LocaldeclContext>(XsRole.Declaration));
            var asg = (AssignmentExpressionSyntax)vd.XsOrigin!.Red<ExpressionStatementSyntax>().Expressions[0]!;
            Assert.Same(vd.Designation, vd.XsOrigin!.Context<XP.DesignationExprContext>(asg.Left));
            Assert.Same(vd.Expression, vd.XsOrigin!.Context<XP.ExpressionContext>(asg.Right));
            var de = vd.Designation.XsOrigin!.Red<DeclarationExpressionSyntax>();
            Assert.Same(vd.Designation._Ids[1], vd.Designation.XsOrigin!.Context<XP.VaridentifierContext>(de.Variables[1]!.Identifier, de.Variables[1]!.Identifier));
            var td = (XP.TypeLocalDesignationContext)stmts[1].Decl;
            var tasg = (AssignmentExpressionSyntax)td.XsOrigin!.Red<ExpressionStatementSyntax>().Expressions[0]!;
            var dt = td.DesignationType;
            Assert.Same(dt, td.XsOrigin!.Context<XP.DesignationTypeExprContext>(tasg.Left));
            var tde = dt.XsOrigin!.Red<DeclarationExpressionSyntax>();
            for (int i = 0; i < 2; i++)
            {
                var loc = dt._Locals[i];
                Assert.Same(loc, dt.XsOrigin!.Context<XP.LocalDesignationContext>(tde.Variables[i]!));
                var v = loc.XsOrigin!.Red<VariableDeclaratorSyntax>();
                Assert.Same(loc.Id, loc.XsOrigin!.Context<XP.VaridentifierContext>(v.Identifier, v.Identifier));
                Assert.Same(loc.Type, loc.XsOrigin!.Context<XP.DatatypeContext>(v.Type!));
            }
        }

        [Fact]
        public void VariableDeclaration_DeclaratorAndType()
        {
            var use = All<XP.BlockStmtContext>(Bridge(
                "FUNCTION F() AS VOID\r\nBEGIN USING LOCAL d := System.IO.MemoryStream{} AS System.IO.MemoryStream\r\nEND USING\r\n")).Single();
            var vd = use.VarDecl;
            var v = vd.XsOrigin!.Red<VariableDeclarationSyntax>();
            Assert.Same(vd.Type, vd.XsOrigin!.Context<XP.DatatypeContext>(v.Type!));
            var dc = vd._Decl[0];
            Assert.Same(dc, vd.XsOrigin!.Context<XP.VariableDeclaratorContext>(v.Declarators[0]!));
            var d = dc.XsOrigin!.Red<VariableDeclaratorSyntax>();
            Assert.Same(dc.Id, dc.XsOrigin!.Context<XP.VaridentifierContext>(d.Identifier, d.Identifier));
            Assert.Same(dc.Expr, dc.XsOrigin!.Context<XP.ExpressionContext>(d.Initializer!));
        }

        [Fact]
        public void Field_Declaration()
        {
            var ctx = All<XP.FieldStmtContext>(Bridge("FUNCTION F() AS VOID\r\nFIELD a, b IN c\r\n")).Single();
            Assert.Same(ctx.Decl, ctx.XsOrigin!.Own<XP.FielddeclContext>(XsRole.Declaration));
            var (fields, alias) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FielddeclParts(ctx.Decl);
            Assert.Equal(ctx.Decl._Fields, fields);
            Assert.Same(ctx.Decl.Alias, alias);
        }

        [Fact]
        public void MemvarStatements_Parts()
        {
            // the parts read from the node are those of the context
            var tree = BridgeMemvars("FUNCTION F()\r\nMEMVAR a, b\r\nPARAMETERS c, d\r\nPRIVATE e, f := 1, g[2, 3], h[4][5], &i, &j := 6\r\nPUBLIC k\r\nRETURN NIL\r\n");
            var stmts = All<XP.MemvardeclStmtContext>(tree).ToList();
            Assert.Equal(4, stmts.Count);
            foreach (var stmt in stmts)
            {
                Assert.Same(stmt.Decl, stmt.XsOrigin!.Own<XP.MemvardeclContext>(XsRole.Declaration));
                var (t, vars, end) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.MemvardeclParts(stmt.Decl);
                Assert.Same(stmt.Decl.T, t);
                Assert.Equal(stmt.Decl._Vars, vars);
                Assert.Same(stmt.Decl.end, end);
                foreach (var v in vars)
                {
                    AssertMemvar(v);
                }
            }
            var locals = stmts[2].Decl._Vars;
            Assert.Equal(6, locals.Count);
            Assert.NotNull(locals[1].Expression);
            Assert.Equal(2, locals[2].ArraySub._ArrayIndex.Count);
            Assert.Equal(2, locals[3].ArraySub._ArrayIndex.Count);
            Assert.NotNull(locals[5].Amp);
        }

        [Fact]
        public void FileWideVariables_Parts()
        {
            var tree = BridgeMemvars("MEMVAR a, b\r\nFIELD c, d IN e\r\nFIELD f\r\nPUBLIC g, h := 1, i[2]\r\nFUNCTION F() AS VOID\r\nRETURN\r\n");
            var decls = All<XP.FilewidevarContext>(tree).ToList();
            Assert.Equal(4, decls.Count);
            foreach (var decl in decls)
            {
                Assert.NotNull(decl.XsOrigin);
                var (token, names, xvars, alias) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FilewidevarParts(decl);
                Assert.Same(decl.Token, token);
                Assert.Equal(decl._Vars.Concat(decl._Fields), names);
                Assert.Equal(decl._XVars, xvars);
                Assert.Same(decl.Alias, alias);
                foreach (var v in xvars)
                {
                    AssertMemvar(v);
                }
            }
            Assert.NotNull(decls[1].Alias);
            Assert.Equal(3, decls[3]._XVars.Count);
        }

        [Fact]
        public void IntrinsicExpressions_Parts()
        {
            var tree = Bridge("FUNCTION F(a AS INT, b AS INT) AS VOID\r\n? _AND(a, b), _OR(a, b, 3), _XOR(a, _NOT(b)), _NOT(a)\r\n", "Core");
            var all = All<XP.IntrinsicExpressionContext>(tree).ToList();
            Assert.Equal(5, all.Count);
            foreach (var c in all)
            {
                Assert.NotNull(c.XsOrigin);
                var (op, exprs, comma) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationCore.IntrinsicParts(c);
                Assert.Same(c.Op, op);
                Assert.Equal(c._Exprs, exprs);
                Assert.Same(c._Exprs.Count > 1 ? c.COMMA()[0].Symbol : null, comma);
            }
            Assert.Equal(3, all[1]._Exprs.Count);
        }

        [Fact]
        public void AccessMember_ThisReference()
        {
            // SELF.n, SELF:n, o.n and an expression that starts with SELF: only the first is a this reference
            var tree = Bridge("CLASS C\r\nEXPORT n AS INT\r\nEXPORT o AS C\r\nMETHOD M() AS VOID\r\n? SELF.n, SELF:n, o.n, SELF:o.n\r\nEND CLASS\r\n", "Core", "allowdot+");
            var all = All<XP.AccessMemberContext>(tree).ToList();
            Assert.Equal(5, all.Count);
            foreach (var c in all)
            {
                var (expr, op, name) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationCore.AccessMemberParts(c.XsOrigin!);
                Assert.Same(c.Expr, expr);
                Assert.Same(c.Op, op);
                Assert.Equal(c.HasThisReference, LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationCore.HasThisReference(op, expr));
            }
            Assert.Equal(new[] { true, false, false, false, false }, all.Select(c => c.HasThisReference));
        }

        [Fact]
        public void FoxStatements_Parts()
        {
            // the parts read from the nodes of the FoxPro statements are those of the contexts
            var tree = Bridge("PUBLIC gA, &gB, gC := 1\r\nFUNCTION F\r\nLPARAMETERS n AS INT, M.s, t AS STRING OF Lib\r\n" +
                "PRIVATE pA, M.pB := 2 AS INT\r\nPUBLIC ARRAY pa(2)\r\nDIMENSION da(2, 3), &db[4], o.Items(5)\r\nLOCAL ARRAY la(3)\r\n" +
                "= F(1)\r\n\\Text\r\n\\\\More\r\nRETURN NIL\r\n", "FoxPro", "memvar+");
            var wide = All<XP.FilewidevarContext>(tree).Single();
            Assert.NotNull(wide.XsOrigin);
            Assert.Equal(wide._FoxVars, LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FilewideFoxVars(wide));
            Assert.Same(wide.Token, LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FilewidevarParts(wide).Token);
            foreach (var decl in All<XP.FoxmemvardeclContext>(tree))
            {
                Assert.Same(decl, ((XP.FoxmemvardeclStmtContext)decl.Parent).XsOrigin!.Own<XP.FoxmemvardeclContext>(XsRole.Declaration));
                var (t, vars, end) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FoxmemvardeclParts(decl);
                Assert.Same(decl.T, t);
                Assert.Equal(decl._FoxVars, vars);
                Assert.Same(decl.end, end);
            }
            var memvars = All<XP.FoxmemvarContext>(tree).ToList();
            Assert.Equal(5, memvars.Count);
            foreach (var v in memvars)
            {
                Assert.NotNull(v.XsOrigin);
                var (t, amp, id, expression, xt) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FoxmemvarParts(v);
                Assert.Same(v.T, t);
                Assert.Same(v.Amp, amp);
                Assert.Same(v.Id, id);
                Assert.Same(v.Expression, expression);
                Assert.Same(v.XT, xt);
            }
            var lps = All<XP.FoxlparametersContext>(tree).Single();
            Assert.Same(lps, ((XP.FoxlparametersStmtContext)lps.Parent).XsOrigin!.Own<XP.FoxlparametersContext>(XsRole.Declaration));
            var (lt, ps, lend) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FoxlparametersParts(lps);
            Assert.Same(lps.T, lt);
            Assert.Equal(lps._LParameters, ps);
            Assert.Same(lps.end, lend);
            foreach (var p in ps)
            {
                var (t, name, xt) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FoxlparameterParts(p);
                Assert.Same(p.T, t);
                Assert.Same(p.Name, name);
                Assert.Same(p.XT, xt);
            }
            foreach (var decl in All<XP.FoxdimvardeclContext>(tree))
            {
                var (vars, end) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FoxdimvardeclParts(decl);
                Assert.Equal(decl._DimVars, vars);
                Assert.Same(decl.end, end);
            }
            var dims = All<XP.FoxdimvarContext>(tree).ToList();
            Assert.Equal(5, dims.Count);
            foreach (var d in dims)
            {
                var (t, amp, id, expr, ds) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FoxdimvarParts(d);
                Assert.Same(d.T, t);
                Assert.Same(d.Amp, amp);
                Assert.Same(d.Id, id);
                Assert.Same(d.Expr, expr);
                Assert.Equal(d._Dims, ds);
            }
            Assert.NotNull(dims[2].Amp);
            Assert.NotNull(dims[3].Expr);
            var types = All<XP.FoxtypedeclContext>(tree).ToList();
            Assert.Equal(3, types.Count);
            foreach (var x in types)
            {
                var (asToken, type) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FoxtypedeclParts(x);
                Assert.Same(x.As, asToken);
                Assert.Same(x.Type, type);
            }
            Assert.NotNull(All<XP.FoxexpressionStmtContext>(tree).Single().XsOrigin);
            Assert.Equal(2, All<XP.FoxtextoutStmtContext>(tree).Count(s => s.XsOrigin != null));
        }

        [Fact]
        public void FoxDllAndClassMembers_Parts()
        {
            var tree = Bridge("DECLARE INTEGER MessageBox IN user32.dll AS MsgBox INTEGER hWnd, STRING @ cText, LONG\r\n" +
                "DECLARE Beep IN kernel32\r\n" +
                "DEFINE CLASS C AS Custom\r\nCount := 3 AS INT\r\nFIELD Total := 10\r\nHIDDEN Secret AS STRING\r\nPROTECTED FIELD Kept AS LOGIC\r\n" +
                "ADD OBJECT Inner AS Custom\r\nADD OBJECT PROTECTED Second AS Custom NOINIT WITH Name := \"x\", Tag := 1\r\n" +
                "IMPLEMENTS IFoo EXCLUDE IN \"lib.dll\"\r\nENDDEFINE\r\n", "FoxPro");
            var dlls = All<XP.FoxdllContext>(tree).ToList();
            Assert.Equal(2, dlls.Count);
            foreach (var d in dlls)
            {
                Assert.NotNull(d.XsOrigin);
                var (attributes, modifiers, type, id, dll, extension, alias, ps) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FoxdllParts(d);
                Assert.Same(d.Attributes, attributes);
                Assert.Same(d.Modifiers, modifiers);
                Assert.Same(d.Type, type);
                Assert.Same(d.Id, id);
                Assert.Same(d.Dll, dll);
                Assert.Same(d.Extension, extension);
                Assert.Same(d.Alias, alias);
                Assert.Equal(d._Params, ps);
                foreach (var p in ps)
                {
                    var (pa, pt, address, name) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FoxdllparamParts(p);
                    Assert.Same(p.Attributes, pa);
                    Assert.Same(p.Type, pt);
                    Assert.Same(p.Address, address);
                    Assert.Same(p.Name, name);
                }
            }
            Assert.NotNull(dlls[0].Extension);
            foreach (var v in All<XP.FoxclassvarsContext>(tree))
            {
                Assert.Same(v, ((XP.FoxclsvarsContext)v.Parent).XsOrigin!.Own<XP.FoxclassvarsContext>(XsRole.Node));
                var (attributes, modifiers, fld, vars, dataType, end) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FoxclassvarsParts(v);
                Assert.Same(v.Attributes, attributes);
                Assert.Same(v.Modifiers, modifiers);
                Assert.Same(v.Fld, fld);
                Assert.Equal(v._Vars, vars);
                Assert.Same(v.DataType, dataType);
                Assert.Same(v.end, end);
            }
            var fields = All<XP.FoxfieldContext>(tree).ToList();
            Assert.Equal(2, fields.Count);
            foreach (var f in fields)
            {
                var (attributes, modifiers, fld, init, dataType, end) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FoxfieldParts(f);
                Assert.Same(f.Modifiers, modifiers);
                Assert.Same(f.Fld, fld);
                Assert.Same(f.Initializer, init);
                Assert.Same(f.DataType, dataType);
                Assert.Same(f.end, end);
            }
            foreach (var i in All<XP.FoxfieldinitializerContext>(tree))
            {
                var (name, expr) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FoxfieldinitializerParts(i);
                Assert.Same(i.Name, name);
                Assert.Same(i.Expr, expr);
            }
            var objects = All<XP.FoxaddobjectclauseContext>(tree).ToList();
            Assert.Equal(2, objects.Count);
            foreach (var a in objects)
            {
                var (attributes, modifiers, id, type, noInit, w, inits, end) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FoxaddobjectclauseParts(a);
                Assert.Same(a.Modifiers, modifiers);
                Assert.Same(a.Id, id);
                Assert.Same(a.Type, type);
                Assert.Same(a.NoInit, noInit);
                Assert.Same(a.W, w);
                Assert.Equal(a._FieldsInits, inits);
                Assert.Same(a.end, end);
            }
            Assert.Equal(2, objects[1]._FieldsInits.Count);
            var impl = All<XP.FoximplementsclauseContext>(tree).Single();
            var (itype, excl, library) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FoximplementsclauseParts(impl);
            Assert.Same(impl.Type, itype);
            Assert.Same(impl.Excl, excl);
            Assert.Same(impl.Library, library);
        }

        [Fact]
        public void FoxClassAndMethods_Parts()
        {
            var tree = Bridge("DEFINE CLASS Demo.Shape<T> AS Custom WHERE T IS CLASS\r\n" +
                "Count := 1\r\n" +
                "PROTECTED FUNCTION Area(n AS INT) AS INT HELPSTRING \"area\" THIS_ACCESS (Count)\r\nRETURN n\r\nENDFUNC\r\n" +
                "PROCEDURE Run\r\nEND PROCEDURE\r\n" +
                "FUNCTION Many(a, b) CLIPPER\r\nRETURN 1\r\n" +
                "ENDDEFINE\r\n" +
                "DEFINE CLASS Plain OLEPUBLIC\r\nENDDEFINE\r\n", "FoxPro");
            var classes = All<XP.FoxclassContext>(tree).ToList();
            Assert.Equal(2, classes.Count);
            foreach (var c in classes)
            {
                Assert.NotNull(c.XsOrigin);
                var (attributes, modifiers, ns, id, typeParameters, baseType, constraints, members, olePublic) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FoxclassParts(c);
                Assert.Same(c.Attributes, attributes);
                Assert.Same(c.Modifiers, modifiers);
                Assert.Same(c.Namespace, ns);
                Assert.Same(c.Id, id);
                Assert.Same(c.TypeParameters, typeParameters);
                Assert.Same(c.BaseType, baseType);
                Assert.Equal(c._ConstraintsClauses, constraints);
                Assert.Equal(c._Members, members);
                Assert.Same(c.OLEPUBLIC()?.Symbol, olePublic);
            }
            Assert.NotNull(classes[0].Namespace);
            Assert.NotNull(classes[1].OLEPUBLIC());
            Assert.Single(classes[0]._ConstraintsClauses);
            Assert.Equal(4, classes[0]._Members.Count);
            Assert.Null(classes[1].BaseType);
            var methods = All<XP.FoxmethodContext>(tree).ToList();
            Assert.Equal(3, methods.Count);
            foreach (var m in methods)
            {
                Assert.NotNull(m.XsOrigin);
                Assert.Same(m, ((XP.FoxclsmethodContext)m.Parent).XsOrigin!.Own<XP.FoxmethodContext>(XsRole.Node));
                Assert.Same(m.Sig, m.XsOrigin!.Own<XP.SignatureContext>(XsRole.Signature));
                var (keyword, helpString, thisAccess, t1, t2) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.FoxmethodClauses(m);
                Assert.Same(m.T.Token, keyword);
                Assert.Same(m.HelpString, helpString);
                Assert.Same(m.ThisAccess, thisAccess);
                Assert.Same(m.T1, t1);
                Assert.Same(m.T2?.Token, t2);
            }
            Assert.NotNull(methods[0].HelpString);
            Assert.NotNull(methods[0].ThisAccess);
            Assert.NotNull(methods[0].T1);
            Assert.NotNull(methods[1].T2);
            Assert.NotNull(methods[2].Sig.CallingConvention!.XsOrigin);
        }

        [Fact]
        public void XppClassAndDeclarations_Parts()
        {
            var tree = Bridge("FINAL CLASS Demo.Counter FROM Base, Second IMPLEMENTS IOne\r\n" +
                "PROTECTED:\r\nVAR nHidden AS INT\r\nVAR a, b AS STRING\r\n" +
                "EXPORTED:\r\nVAR nCount\r\nVAR x IS y IN Base\r\nVAR cName SHARED READONLY ASSIGNMENT HIDDEN NOSAVE\r\n" +
                "METHOD Init\r\nSYNC METHOD Add(n), Twice\r\nMETHOD m IS n IN Base\r\n" +
                "ACCESS ASSIGN METHOD Total VAR nTotal AS INT\r\nACCESS METHOD Size\r\n" +
                "ENDCLASS\r\n" +
                "CLASS Plain\r\nENDCLASS\r\n", "XPP");
            var classes = All<XP.XppclassContext>(tree).ToList();
            Assert.Equal(2, classes.Count);
            foreach (var c in classes)
            {
                Assert.NotNull(c.XsOrigin);
                var (attributes, modifiers, modifierTokens, keyword, id, typeParameters, from, baseTypes, implements, constraints, end) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.XppclassParts(c);
                Assert.Same(c.Attributes, attributes);
                Assert.Same(c.Modifiers, modifiers);
                Assert.Equal(c.Modifiers?._Tokens, modifierTokens);
                Assert.Same(c.C, keyword);
                Assert.Same(c.Id, id);
                Assert.Same(c.TypeParameters, typeParameters);
                Assert.Same(c.From, from);
                Assert.Equal(c._BaseTypes, baseTypes);
                Assert.Equal(c._Implements, implements);
                Assert.Equal(c._ConstraintsClauses, constraints);
                Assert.Same(c.e, end);
                if (c.Modifiers != null)
                {
                    Assert.Equal(c.Modifiers._Tokens, LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.XppModifierTokens(c.Modifiers, null));
                }
            }
            Assert.Equal(2, classes[0]._BaseTypes.Count);
            Assert.NotNull(classes[0].Modifiers);
            foreach (var v in All<XP.XppmethodvisContext>(tree))
            {
                Assert.Same(v.Vis.Token, LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.XppmethodvisToken(v));
            }
            var vars = All<XP.XppclassvarsContext>(tree).ToList();
            Assert.Equal(5, vars.Count);
            foreach (var v in vars)
            {
                Assert.Same(v, ((XP.XppclsvarsContext)v.Parent).XsOrigin!.Own<XP.XppclassvarsContext>(XsRole.Node));
                var (modifierTokens, names, isIn, dataType, shared, readOnly, assignment, assignmentVisibility, nosave) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.XppclassvarsParts(v);
                Assert.Equal(v.Modifiers?._Tokens, modifierTokens);
                Assert.Equal(v._Vars, names);
                Assert.Same(v.Is, isIn);
                Assert.Same(v.DataType, dataType);
                Assert.Same(v.Shared, shared);
                Assert.Same(v.ReadOnly, readOnly);
                Assert.Same(v.Assignment?.Start, assignment);
                Assert.Same(v.Assignment?.xppvisibility().Token, assignmentVisibility);
                Assert.Same(v.Nosave, nosave);
            }
            Assert.Equal(2, vars[1]._Vars.Count);
            Assert.True(vars[3].Is!.ChildCount > 0);
            Assert.NotNull(vars[4].Assignment);
            var decls = All<XP.XppdeclareMethodContext>(tree).ToList();
            Assert.Equal(3, decls.Count);
            foreach (var d in decls)
            {
                var (attributes, modifierTokens, methods, isIn) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.XppdeclareMethodParts(d);
                Assert.Same(d.Attributes, attributes);
                Assert.Equal(d.Modifiers?._Tokens, modifierTokens);
                Assert.Equal(d._Methods, methods);
                Assert.Same(d.Is, isIn);
            }
            Assert.Equal(2, decls[1]._Methods.Count);
            var props = All<XP.XppdeclarepropertyContext>(tree).ToList();
            Assert.Equal(2, props.Count);
            foreach (var p in props)
            {
                var (attributes, accessors, modifierTokens, m, id, varName, type, end) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.XppdeclarepropertyParts(p);
                Assert.Same(p.Attributes, attributes);
                Assert.Equal(p.Accessors._Tokens, accessors);
                Assert.Equal(p.Accessors._Tokens, LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.XppAccessorTokens(p.Accessors));
                Assert.Equal(p.Modifiers?._Tokens, modifierTokens);
                Assert.Same(p.M, m);
                Assert.Same(p.Id, id);
                Assert.Same(p.VarName, varName);
                Assert.Same(p.Type, type);
                Assert.Same(p.end, end);
            }
            Assert.NotNull(props[0].VarName);
        }

        [Fact]
        public void XppMethods_Parts()
        {
            var tree = Bridge("CLASS Shape\r\nEXPORTED:\r\n" +
                "INLINE METHOD Init(n)\r\nRETURN SELF\r\n" +
                "INLINE ACCESS ASSIGN CLASS METHOD Size(n) AS INT\r\nRETURN 1\r\n" +
                "METHOD Area\r\nMETHOD Arrow\r\n" +
                "ENDCLASS\r\n" +
                "METHOD Shape:Area()\r\nRETURN 1\r\n" +
                "ACCESS CLASS METHOD Typed(n AS INT) AS INT STRICT\r\nRETURN n\r\n" +
                "METHOD Shape:Arrow() => 42\r\n", "XPP");
            var inlines = All<XP.XppinlineMethodContext>(tree).ToList();
            Assert.Equal(2, inlines.Count);
            foreach (var m in inlines)
            {
                Assert.Same(m, ((XP.XppclsinlinemethodContext)m.Parent).XsOrigin!.Own<XP.XppinlineMethodContext>(XsRole.Node));
                Assert.Same(m.Sig, m.XsOrigin!.Own<XP.SignatureContext>(XsRole.Signature));
                Assert.Same(m.Modifiers, m.Modifiers == null ? null : m.XsOrigin.Own<XP.XppmemberModifiersContext>(XsRole.Modifiers));
                Assert.Equal(m.Accessors?._Tokens, LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.XppAccessorTokens(m.Accessors));
                if (m.Modifiers != null)
                {
                    Assert.Equal(m.Modifiers._Tokens, LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.XppModifierTokens(m.Modifiers, null));
                }
                var (expressionBody, statements) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.XppMethodBody(m);
                Assert.Same(m.Sig.ExpressionBody, expressionBody);
                Assert.Same(m.StmtBlk, statements);
            }
            Assert.NotNull(inlines[1].Accessors);
            var methods = All<XP.XppmethodContext>(tree).ToList();
            Assert.Equal(3, methods.Count);
            foreach (var m in methods)
            {
                Assert.Same(m.Sig, m.XsOrigin!.Own<XP.SignatureContext>(XsRole.Signature));
                Assert.Equal(m.Accessors?._Tokens, LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.XppAccessorTokens(m.Accessors));
                if (m.Modifiers != null)
                {
                    Assert.Same(m.Modifiers, m.XsOrigin.Own<XP.XppmemberModifiersContext>(XsRole.Modifiers));
                    Assert.Equal(m.Modifiers._Tokens, LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.XppModifierTokens(m.Modifiers, null));
                }
                var (expressionBody, statements) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.XppMethodBody(m);
                Assert.Same(m.Sig.ExpressionBody, expressionBody);
                Assert.Same(m.StmtBlk, statements);
            }
            Assert.NotNull(methods[0].ClassId);
            Assert.Null(methods[1].ClassId);
            Assert.NotNull(methods[1].Sig.CallingConvention);
            Assert.NotNull(methods[2].Sig.ExpressionBody);
        }

        private static void AssertMemvar(XP.MemvarContext v)
        {
            Assert.NotNull(v.XsOrigin);
            var (t, amp, id, arraySub, expression) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationRT.MemvarParts(v);
            Assert.Same(v.T, t);
            Assert.Same(v.Amp, amp);
            Assert.Same(v.Id.Id, id);
            Assert.Same(v.ArraySub, arraySub);
            Assert.Same(v.Expression, expression);
        }

        private static XSharpParserRuleContext BridgeMemvars(string source) => Bridge(source, "VO", "memvar+");

        [Fact]
        public void Parameter_AttributesBlocksAndArguments()
        {
            var p = All<XP.ParameterContext>(Bridge(
                "FUNCTION F([param: NotNull] [Foo(1, Bar := 2)] x AS INT) AS VOID\r\n", "Core")).Single();
            var s = p.XsOrigin!.Red<ParameterSyntax>();
            var attrs = p.Attributes;
            Assert.Same(attrs, p.XsOrigin!.Attributes<XP.AttributesContext>(s.AttributeLists));
            var lists = attrs.XsOrigin!.Items<AttributeListSyntax>().ToList();
            Assert.Equal(2, lists.Count);
            Assert.Same(attrs._AttrBlk[0], attrs.XsOrigin!.Context<XP.AttributeBlockContext>(lists[0]));
            Assert.Same(attrs._AttrBlk[1], attrs.XsOrigin!.Context<XP.AttributeBlockContext>(lists[1]));
            var blk = attrs._AttrBlk[0];
            var list = blk.XsOrigin!.Red<AttributeListSyntax>();
            Assert.Same(blk.Target, blk.XsOrigin!.ContextOpt<XP.AttributeTargetContext>(list.Target));
            Assert.Same(blk._Attributes[0], blk.XsOrigin!.Context<XP.AttributeContext>(list.Attributes[0]));
            Assert.Null(attrs._AttrBlk[1].Target);
            var attr = attrs._AttrBlk[1]._Attributes[0];
            var a = attr.XsOrigin!.Red<AttributeSyntax>();
            Assert.Same(attr.Name, attr.XsOrigin!.Context<XP.NameContext>(a.Name));
            Assert.Same(attr._Params[0], attr.XsOrigin!.Context<XP.AttributeParamContext>(a.ArgumentList!.Arguments[0]));
            Assert.Same(attr._Params[1], attr.XsOrigin!.Context<XP.AttributeParamContext>(a.ArgumentList!.Arguments[1]));
            var prop = (XP.PropertyAttributeParamContext)attr._Params[1];
            var arg = prop.XsOrigin!.Red<AttributeArgumentSyntax>();
            Assert.Same(prop.Name, prop.XsOrigin!.Context<XP.IdentifierNameContext>(arg.Name!));
            Assert.Same(prop.Expr, prop.XsOrigin!.Context<XP.ExpressionContext>(arg.Expression));
            var expr = (XP.ExprAttributeParamContext)attr._Params[0];
            Assert.Same(expr.Expr, expr.XsOrigin!.Context<XP.ExpressionContext>(expr.XsOrigin!.Red<AttributeArgumentSyntax>().Expression));
        }

        [Fact]
        public void ParameterList_ParametersAndParts()
        {
            // the parameterDeclMods context has the parameter's node as its origin and is keyed by the AS/REF token
            var lists = All<XP.ParameterListContext>(Bridge(
                "FUNCTION F(a := 1 AS INT, b REF INT, c) AS VOID\r\nFUNCTION G(x AS INT, ...) AS VOID\r\n")).ToList();
            var o = lists[0].XsOrigin!;
            var ps = o.Red<ParameterListSyntax>().Parameters;
            Assert.Equal(3, ps.Count);
            for (int i = 0; i < ps.Count; i++)
            {
                Assert.Same(lists[0]._Params[i], o.Context<XP.ParameterContext>(ps[i]));
            }
            var p0 = lists[0]._Params[0];
            var s = p0.XsOrigin!.Red<ParameterSyntax>();
            Assert.Same(p0.Id, p0.XsOrigin!.Context<XP.IdentifierContext>(s.Identifier));
            Assert.Same(p0.Default, p0.XsOrigin!.Context<XP.ExpressionContext>(s.DefaultValue!));
            Assert.Same(p0.Modifiers, p0.XsOrigin!.Context<XP.ParameterDeclModsContext>(s.AsKeyword));
            Assert.Same(p0.Type, p0.XsOrigin!.Context<XP.DatatypeContext>(s.Type!));
            Assert.Same(p0.XsOrigin!.Green, p0.Modifiers.XsOrigin!.Green);
            var p1 = lists[0]._Params[1];
            Assert.Same(p1.Modifiers, p1.XsOrigin!.Context<XP.ParameterDeclModsContext>(p1.XsOrigin!.Red<ParameterSyntax>().AsKeyword));
            var p2 = lists[0]._Params[2];
            Assert.Null(p2.Modifiers);
            Assert.Null(p2.XsOrigin!.Token(p2.XsOrigin!.Red<ParameterSyntax>().AsKeyword));
            var e = lists[1]._Params[1];
            Assert.Same(e.Ellipsis, e.XsOrigin!.Token(e.XsOrigin!.Red<ParameterSyntax>().Identifier));
        }

        [Fact]
        public void TypeParameters_AndConstraints()
        {
            var tree = Bridge("CLASS Gen<[Foo] IN T, U> WHERE T IS CLASS, NEW() WHERE U IS System.IComparable\r\nEND CLASS\r\n");
            var tps = All<XP.TypeparametersContext>(tree).Single();
            var list = tps.XsOrigin!.Red<TypeParameterListSyntax>();
            Assert.Same(tps._TypeParams[0], tps.XsOrigin!.Context<XP.TypeparameterContext>(list.Parameters[0]));
            Assert.Same(tps._TypeParams[1], tps.XsOrigin!.Context<XP.TypeparameterContext>(list.Parameters[1]));
            var tp = tps._TypeParams[0];
            var s = tp.XsOrigin!.Red<TypeParameterSyntax>();
            Assert.Same(tp.Id, tp.XsOrigin!.Context<XP.IdentifierContext>(s.Identifier));
            Assert.Same(tp.VarianceKeyword, tp.XsOrigin!.Token(s.VarianceKeyword));
            Assert.Same(tp.Attributes, tp.XsOrigin!.Attributes<XP.AttributesContext>(s.AttributeLists));
            var clauses = All<XP.TypeparameterconstraintsclauseContext>(tree).ToList();
            var c = clauses[0].XsOrigin!.Red<TypeParameterConstraintClauseSyntax>();
            Assert.Same(clauses[0].Name, clauses[0].XsOrigin!.Context<XP.IdentifierNameContext>(c.Name));
            Assert.Same(clauses[0]._Constraints[0], clauses[0].XsOrigin!.Context<XP.TypeparameterconstraintContext>(c.Constraints[0]));
            Assert.Same(clauses[0]._Constraints[1], clauses[0].XsOrigin!.Context<XP.TypeparameterconstraintContext>(c.Constraints[1]));
            var cs = (XP.ClassOrStructConstraintContext)clauses[0]._Constraints[0];
            Assert.Same(cs.Key, cs.XsOrigin!.Token(cs.XsOrigin!.Red<ClassOrStructConstraintSyntax>().Keyword));
            Assert.NotNull(clauses[0]._Constraints[1].XsOrigin);
            var tc = (XP.TypeConstraintContext)clauses[1]._Constraints[0];
            Assert.Same(tc.Type, tc.XsOrigin!.Context<XP.TypeNameContext>(tc.XsOrigin!.Red<TypeConstraintSyntax>().Type));
        }

        [Fact]
        public void GlobalAttributes_TargetAndAttributes()
        {
            var g = All<XP.GlobalAttributesContext>(Bridge(
                "[assembly: System.Reflection.AssemblyFileVersion(\"1.2.*\")]\r\nFUNCTION F() AS VOID\r\n")).Single();
            var list = g.XsOrigin!.Red<GlobalAttributeDeclarationSyntax>().AttributeList;
            Assert.Same(g.Target, g.XsOrigin!.Context<XP.GlobalAttributeTargetContext>(list.Target!));
            Assert.Same(g._Attributes[0], g.XsOrigin!.Context<XP.AttributeContext>(list.Attributes[0]));
        }

        [Fact]
        public void Funcproc_SignatureModifiersAndBody()
        {
            // the signature, the modifiers and the calling convention have the function's node as their origin
            var ctxs = All<XP.FuncprocContext>(Bridge(
                "STATIC FUNCTION F<T>(a AS T) AS T WHERE T IS CLASS => a\r\nFUNCTION G(a AS INT) AS INT PASCAL\r\nRETURN a\r\n")).ToList();
            var ctx = ctxs[0];
            var o = ctx.XsOrigin!;
            var f = o.Red<FunctionDeclarationSyntax>();
            Assert.Same(ctx.Sig, o.Own<XP.SignatureContext>(XsRole.Signature));
            Assert.Same(ctx.Modifiers, o.Own<XP.FuncprocModifiersContext>(XsRole.Modifiers));
            Assert.Same(o.Green, ctx.Sig.XsOrigin!.Green);
            Assert.Same(o.Green, ctx.Modifiers.XsOrigin!.Green);
            Assert.Null(ctx.CC);
            var g = ctxs[1];
            Assert.Same(g.XsOrigin!.Green, g.CC.XsOrigin!.Green);
            Assert.Same(g.CC, g.XsOrigin!.Context<XP.CallingconventionContext>(g.XsOrigin!.Red<FunctionDeclarationSyntax>().CallingConvention));
            Assert.Same(g.Sig.Stop, g.XsOrigin!.Token(XsSignature.Of(g.XsOrigin!.Red<FunctionDeclarationSyntax>()).LastToken));
            Assert.Same(ctx.Id, o.Context<XP.IdentifierContext>(f.Identifier));
            Assert.Same(ctx.TypeParameters, o.Context<XP.TypeparametersContext>(f.TypeParameterList!));
            Assert.Same(ctx.ParamList, o.Context<XP.ParameterListContext>(f.ParameterList!));
            Assert.Same(ctx.ReturnType, o.Context<XP.DatatypeContext>(f.ReturnType!));
            Assert.Same(ctx._ConstraintsClauses[0], o.Context<XP.TypeparameterconstraintsclauseContext>(f.ConstraintClauses[0]));
            Assert.Same(ctx.Sig.ExpressionBody, o.Context<XP.ExpressionContext>(f.ExpressionBody!.Expression));
            Assert.Same(ctx.end, o.Context<XP.EosContext>(f.Eos));
            Assert.Same(ctx.StmtBlk, o.Context<XP.StatementBlockContext>(f.Body));
            Assert.Same(ctx.Sig.Stop, o.Token(XsSignature.Of(f).LastToken));
        }

        [Fact]
        public void Funcproc_InitExitAndSignatureStop()
        {
            var ctxs = All<XP.FuncprocContext>(Bridge(
                "PROCEDURE P _INIT1\r\nRETURN\r\nFUNCTION G(x AS INT, y) AS INT\r\nRETURN x\r\nFUNCTION H<T>() CLIPPER\r\nRETURN NIL\r\n")).ToList();
            var o = ctxs[0].XsOrigin!;
            var p = o.Red<FunctionDeclarationSyntax>();
            Assert.Same(ctxs[0].InitExit, o.Token(p.InitExitClause));
            Assert.Null(ctxs[0].Sig.ParamList);
            Assert.Same(ctxs[0].Sig.Stop, o.Token(XsSignature.Of(p).LastToken));
            foreach (var ctx in ctxs.Skip(1))
            {
                Assert.Same(ctx.Sig.Stop, ctx.XsOrigin!.Token(XsSignature.Of(ctx.XsOrigin!.Red<FunctionDeclarationSyntax>()).LastToken));
            }
        }

        [Fact]
        public void LocalFunction_StatementAndDeclaration()
        {
            // the statement and the declaration are both built from the local function node
            var stmts = All<XP.LocalFunctionStmtContext>(Bridge(
                "FUNCTION F() AS VOID\r\nUNSAFE LOCAL FUNCTION G(x AS INT) AS INT\r\nRETURN x\r\nEND FUNCTION\r\nLOCAL PROCEDURE H(y)\r\nEND PROCEDURE\r\n")).ToList();
            var stmt = stmts[0];
            var o = stmt.XsOrigin!;
            var lf = o.Red<LocalFunctionStatementSyntax>();
            var decl = stmt.Decl;
            Assert.Same(decl, o.Own<XP.LocalfuncprocContext>(XsRole.Declaration));
            Assert.Same(o.Green, decl.XsOrigin!.Green);
            Assert.Same(decl.Modifiers, o.Own<XP.LocalfuncprocModifiersContext>(XsRole.Modifiers));
            Assert.Same(decl.Sig, o.Own<XP.SignatureContext>(XsRole.Signature));
            Assert.Same(decl.Id, o.Context<XP.IdentifierContext>(lf.Identifier));
            Assert.Same(decl.ReturnType, o.Context<XP.DatatypeContext>(lf.ReturnType!));
            Assert.Same(decl.end, o.Context<XP.EosContext>(lf.Eos));
            Assert.Same(decl.StmtBlk, o.Context<XP.StatementBlockContext>(lf.Body));
            Assert.Same(decl.Sig.Stop, o.Token(XsSignature.Of(lf).LastToken));
            var o1 = stmts[1].XsOrigin!;
            Assert.Null(stmts[1].Decl.Modifiers);
            Assert.Same(stmts[1].Decl.Sig.Stop, o1.Token(XsSignature.Of(o1.Red<LocalFunctionStatementSyntax>()).LastToken));
        }

        [Fact]
        public void Method_PartsAndOrigins()
        {
            // the method, its signature, its modifiers and its calling convention have the method's node as their origin
            var ctxs = All<XP.MethodContext>(Bridge(
                "CLASS C IMPLEMENTS System.IDisposable\r\n" +
                "PUBLIC METHOD M<T>(x AS INT) AS T WHERE T IS NEW()\r\nRETURN T{}\r\nEND METHOD\r\n" +
                "METHOD System.IDisposable.Dispose() AS VOID PASCAL\r\n" +
                "END CLASS\r\n" +
                "ACCESS A AS INT CLASS C\r\nRETURN 1\r\n")).ToList();
            var ctx = ctxs[0];
            var o = ctx.XsOrigin!;
            var m = o.Red<MethodDeclarationSyntax>();
            Assert.Same(ctx.Sig, o.Own<XP.SignatureContext>(XsRole.Signature));
            Assert.Same(ctx.Modifiers, o.Own<XP.MemberModifiersContext>(XsRole.Modifiers));
            Assert.Same(o.Green, ctx.Sig.XsOrigin!.Green);
            Assert.Same(o.Green, ctx.Modifiers.XsOrigin!.Green);
            Assert.Same(ctx.T.Token, o.Token(m.Keyword));
            Assert.Same(ctx.Id, o.Context<XP.IdentifierContext>(m.Identifier));
            Assert.Same(ctx.TypeParameters, o.Context<XP.TypeparametersContext>(m.TypeParameterList!));
            Assert.Same(ctx.ParamList, o.Context<XP.ParameterListContext>(m.ParameterList!));
            Assert.Same(ctx.ReturnType, o.Context<XP.DatatypeContext>(m.ReturnType!));
            Assert.Same(ctx._ConstraintsClauses[0], o.Context<XP.TypeparameterconstraintsclauseContext>(m.ConstraintClauses[0]));
            Assert.Same(ctx.end, o.Context<XP.EosContext>(m.Eos));
            Assert.Same(ctx.StmtBlk, o.Context<XP.StatementBlockContext>(m.Body));
            Assert.Same(ctx.T2.Token, o.Token(m.End!.TrailingToken));
            Assert.Same(ctx.Sig.Stop, o.Token(XsSignature.Of(m).LastToken));

            var d = ctxs[1];
            var od = d.XsOrigin!;
            var md = od.Red<MethodDeclarationSyntax>();
            Assert.Null(d.Modifiers);
            Assert.Same(d.ExplicitIface, od.Context<XP.NameDotContext>(md.ExplicitInterface!));
            Assert.Same(d.CC, od.Context<XP.CallingconventionContext>(md.CallingConvention));
            Assert.Same(od.Green, d.CC.XsOrigin!.Green);
            Assert.Same(d.Sig.Stop, od.Token(XsSignature.Of(md).LastToken));

            var a = ctxs[2];
            var oa = a.XsOrigin!;
            Assert.Same(a.ClassId, oa.Context<XP.IdentifierContext>(oa.Red<MethodDeclarationSyntax>().ClassName));
        }

        [Fact]
        public void Constructor_ChainBodyAndParts()
        {
            // a chain call is registered by the body's first statement; the body keeps the position of that statement
            var ctxs = All<XP.ConstructorContext>(Bridge(
                "CLASS C INHERIT System.Object\r\n" +
                "STATIC CONSTRUCTOR()\r\n" +
                "CONSTRUCTOR(a AS INT) PASCAL\r\nSUPER()\r\nRETURN\r\nEND CONSTRUCTOR\r\n" +
                "CONSTRUCTOR(s AS STRING) => System.Console.WriteLine(s)\r\n" +
                "END CLASS\r\n")).ToList();
            var s = ctxs[0];
            Assert.Same(s.Modifiers, s.XsOrigin!.Own<XP.ConstructorModifiersContext>(XsRole.Modifiers));
            Assert.Same(s.XsOrigin!.Green, s.Modifiers.XsOrigin!.Green);
            Assert.Null(s.Chain);

            var ctx = ctxs[1];
            var o = ctx.XsOrigin!;
            var c = o.Red<ConstructorDeclarationSyntax>();
            Assert.Null(ctx.Modifiers);
            Assert.Same(ctx.ParamList, o.Context<XP.ParameterListContext>(c.ParameterList!));
            Assert.Same(ctx.CallingConvention, o.Context<XP.CallingconventionContext>(c.CallingConvention));
            Assert.Same(o.Green, ctx.CallingConvention.XsOrigin!.Green);
            Assert.NotNull(ctx.Chain);
            Assert.Same(ctx.Chain, o.TryContext<XSharpParserRuleContext>(c.Body.Statements[0]));
            Assert.Same(ctx.StmtBlk, o.Context<XP.StatementBlockContext>(c.Body));
            Assert.Single(ctx.StmtBlk._Stmts);
            Assert.Same(ctx.end, o.Context<XP.EosContext>(c.Eos));

            var e = ctxs[2];
            var oe = e.XsOrigin!;
            var ce = oe.Red<ConstructorDeclarationSyntax>();
            Assert.Same(e.ExpressionBody, oe.Context<XP.ExpressionContext>(ce.ExpressionBody!.Expression));
            Assert.Null(e.Chain);
        }

        [Fact]
        public void Destructor_Parts()
        {
            var ctxs = All<XP.DestructorContext>(Bridge(
                "CLASS C\r\nEND CLASS\r\nCLASS D\r\nDESTRUCTOR() => System.GC.KeepAlive(1)\r\nEND CLASS\r\n" +
                "UNSAFE DESTRUCTOR CLASS C\r\nRETURN\r\n")).ToList();
            var x = ctxs[0];
            var ox = x.XsOrigin!;
            var dx = ox.Red<DestructorDeclarationSyntax>();
            Assert.Same(x.ExpressionBody, ox.Context<XP.ExpressionContext>(dx.ExpressionBody!.Expression));
            Assert.Same(x.end, ox.Context<XP.EosContext>(dx.Eos));

            var ctx = ctxs[1];
            var o = ctx.XsOrigin!;
            var d = o.Red<DestructorDeclarationSyntax>();
            Assert.Same(ctx.Modifiers, o.Own<XP.DestructorModifiersContext>(XsRole.Modifiers));
            Assert.Same(ctx.ClassId, o.Context<XP.IdentifierContext>(d.ClassName));
            Assert.Same(ctx.StmtBlk, o.Context<XP.StatementBlockContext>(d.Body));
        }

        [Fact]
        public void Type_PartsAndMembers()
        {
            // a class member is the classmember context of the member's node (role Member); the member's own context is its child
            var root = Bridge(
                "BEGIN NAMESPACE N\r\n" +
                "[System.Serializable];\r\n" +
                "PUBLIC PARTIAL CLASS A.B<T> INHERIT System.Object IMPLEMENTS System.IDisposable WHERE T IS NEW()\r\n" +
                "METHOD Dispose() AS VOID\r\n" +
                "CLASS Inner\r\nEND CLASS\r\n" +
                "END CLASS\r\n" +
                "END NAMESPACE\r\n" +
                "INTERFACE I INHERIT System.IDisposable\r\nEND INTERFACE\r\n" +
                "RECORD STRUCTURE S(X AS INT) IMPLEMENTS System.ICloneable\r\nEND STRUCTURE\r\n");
            var ns = All<XP.Namespace_Context>(root).Single();
            var on = ns.XsOrigin!;
            var n = on.Red<NamespaceDeclarationSyntax>();
            Assert.Same(ns.Name, on.Context<XP.NameContext>(n.Name));
            Assert.Same(ns.e, on.Context<XP.EosContext>(n.Eos));
            Assert.Same(ns._Entities[0], on.Context<XP.EntityContext>(n.Members[0], XsRole.Member));

            var ctx = All<XP.Class_Context>(root).First();
            var o = ctx.XsOrigin!;
            var t = o.Red<TypeDeclarationSyntax>();
            Assert.Same(ns._Entities[0], ctx.Parent);
            Assert.Same(ctx.C, o.Token(t.Keyword));
            Assert.Same(ctx.Attributes, o.Attributes<XP.AttributesContext>(t.AttributeLists));
            Assert.Same(ctx.Modifiers, o.Own<XP.ClassModifiersContext>(XsRole.Modifiers));
            Assert.Same(o.Green, ctx.Modifiers.XsOrigin!.Green);
            Assert.Same(ctx.Namespace, o.Context<XP.NameDotContext>(t.NamePrefix!));
            Assert.Same(ctx.Id, o.Context<XP.IdentifierContext>(t.Identifier));
            Assert.Same(ctx.TypeParameters, o.Context<XP.TypeparametersContext>(t.TypeParameterList!));
            Assert.Same(ctx.BaseType, o.Context<XP.DatatypeContext>(t.BaseTypes[0]));
            Assert.Same(ctx._Implements[0], o.Context<XP.DatatypeContext>(t.Interfaces[0]));
            Assert.Same(ctx._ConstraintsClauses[0], o.Context<XP.TypeparameterconstraintsclauseContext>(t.ConstraintClauses[0]));
            Assert.Same(ctx.e, o.Context<XP.EosContext>(t.Eos));
            Assert.Equal(2, ctx._Members.Count);
            var method = Assert.IsType<XP.ClsmethodContext>(ctx._Members[0]);
            Assert.Same(method, o.Context<XP.ClassmemberContext>(t.Members[0], XsRole.Member));
            Assert.Same(method.Member, o.Context<XP.MethodContext>(t.Members[0]));
            Assert.Same(method.Member, method.XsOrigin!.Own<XSharpParserRuleContext>(XsRole.Node));
            var nested = Assert.IsType<XP.NestedClassContext>(ctx._Members[1]);
            Assert.Same(nested.Member, o.Context<XP.Class_Context>(t.Members[1]));

            var i = All<XP.Interface_Context>(root).Single();
            var oi = i.XsOrigin!;
            Assert.Null(i.Modifiers);
            Assert.Same(i._Parents[0], oi.Context<XP.DatatypeContext>(oi.Red<TypeDeclarationSyntax>().BaseTypes[0]));

            var s = All<XP.Structure_Context>(root).Single();
            var os = s.XsOrigin!;
            var ts = os.Red<TypeDeclarationSyntax>();
            Assert.Same(s.R, os.Token(ts.RecordKeyword));
            Assert.Same(s.S, os.Token(ts.Keyword));
            Assert.Same(s.ParamList, os.Context<XP.ParameterListContext>(ts.ParameterList!));
            Assert.Same(s._Implements[0], os.Context<XP.DatatypeContext>(ts.Interfaces[0]));
        }

        [Fact]
        public void DelegateEnumUsing_Parts()
        {
            var root = Bridge(
                "USING SC := System.Console\r\n" +
                "USING STATIC System.Math\r\n" +
                "INTERNAL DELEGATE D<T>(a AS T) AS T WHERE T IS STRUCT\r\n" +
                "DELEGATE L(a, b) CLIPPER\r\n" +
                "ENUM E AS BYTE\r\n[System.Obsolete];\r\nA := 1\r\nB\r\nEND ENUM\r\n");
            var usings = All<XP.Using_Context>(root).ToList();
            var ou = usings[0].XsOrigin!;
            var u = ou.Red<UsingDirectiveSyntax>();
            Assert.Same(usings[0].Alias, ou.Context<XP.IdentifierNameContext>(u.Alias!));
            Assert.Same(usings[0].Name, ou.Context<XP.NameContext>(u.Name));
            Assert.Same(usings[1].Static, usings[1].XsOrigin!.Token(usings[1].XsOrigin!.Red<UsingDirectiveSyntax>().StaticKeyword));
            Assert.Null(usings[1].Alias);

            var delegates = All<XP.Delegate_Context>(root).ToList();
            var d = delegates[0];
            var od = d.XsOrigin!;
            var dd = od.Red<DelegateDeclarationSyntax>();
            Assert.Same(d.D, od.Token(dd.DelegateKeyword));
            Assert.Same(d.Modifiers, od.Own<XP.ClassModifiersContext>(XsRole.Modifiers));
            Assert.Same(d.Id, od.Context<XP.IdentifierContext>(dd.Identifier));
            Assert.Same(d.TypeParameters, od.Context<XP.TypeparametersContext>(dd.TypeParameterList!));
            Assert.Same(d.ParamList, od.Context<XP.ParameterListContext>(dd.ParameterList!));
            Assert.Same(d.Type, od.Context<XP.DatatypeContext>(dd.ReturnType!));
            Assert.Same(d._ConstraintsClauses[0], od.Context<XP.TypeparameterconstraintsclauseContext>(dd.ConstraintClauses[0]));
            Assert.Same(d.e, od.Token(dd.Eos));
            var l = delegates[1];
            var ol = l.XsOrigin!;
            Assert.Null(l.Type);
            Assert.Same(l.CallingConvention, ol.Context<XP.CallingconventionContext>(ol.Red<DelegateDeclarationSyntax>().CallingConvention!));
            Assert.Same(ol.Green, l.CallingConvention.XsOrigin!.Green);

            var e = All<XP.Enum_Context>(root).Single();
            var oe = e.XsOrigin!;
            var en = oe.Red<EnumDeclarationSyntax>();
            Assert.Same(e.Type, oe.Context<XP.DatatypeContext>(en.BaseType!));
            Assert.Same(e.e, oe.Context<XP.EosContext>(en.Eos));
            Assert.Equal(2, e._Members.Count);
            var m = e._Members[0];
            var om = m.XsOrigin!;
            var em = om.Red<EnumMemberDeclarationSyntax>();
            Assert.Same(m, oe.Context<XP.EnummemberContext>(en.Members[0]));
            Assert.Same(m.Attributes, om.Attributes<XP.AttributesContext>(em.AttributeLists));
            Assert.Same(m.Id, om.Context<XP.IdentifierContext>(em.Identifier));
            Assert.Same(m.Expr, om.Context<XP.ExpressionContext>(em.Value!));
            Assert.Null(e._Members[1].Expr);
        }


        [Fact]
        public void FieldEventOperator_Parts()
        {
            var root = Bridge(
                "CLASS C\r\n" +
                "[System.Obsolete];\r\nPROTECTED STATIC a := 1, b AS INT\r\n" +
                "PUBLIC EVENT E1 AS System.EventHandler ADD h += value REMOVE h -= value\r\n" +
                "PROTECTED EVENT E2 AS System.EventHandler\r\nPRIVATE ADD => h += value\r\nREMOVE\r\nh -= value\r\nEND REMOVE\r\nEND EVENT\r\n" +
                "STATIC OPERATOR >>(x AS C, n AS INT) AS C => x\r\n" +
                "STATIC OPERATOR IMPLICIT(x AS C) AS INT\r\nRETURN 0\r\n" +
                "END CLASS\r\n");
            var f = All<XP.ClassvarsContext>(root).Single();
            var of = f.XsOrigin!;
            var fd = of.Red<FieldDeclarationSyntax>();
            Assert.Same(f, ((XP.ClsvarsContext)f.Parent).XsOrigin!.Own<XP.ClassvarsContext>(XsRole.Node));
            Assert.Same(f.Attributes, of.Attributes<XP.AttributesContext>(fd.AttributeLists));
            Assert.Same(f.Modifiers, of.Own<XP.ClassvarModifiersContext>(XsRole.Modifiers));
            Assert.Equal(2, f._Vars.Count);
            Assert.Same(f._Vars[1], of.Context<XP.ClassvarContext>(fd.Declarators[1]));
            // a classvar is lowered from its context
            Assert.Null(f._Vars[1].XsOrigin);

            var events = All<XP.Event_Context>(root).ToList();
            var e1 = events[0];
            var o1 = e1.XsOrigin!;
            var ev1 = o1.Red<EventDeclarationSyntax>();
            Assert.Same(e1, ((XP.NestedEventContext)e1.Parent).XsOrigin!.Own<XP.Event_Context>(XsRole.Node));
            Assert.Same(e1.E, o1.Token(ev1.EventKeyword));
            Assert.Same(e1.Modifiers, o1.Own<XP.MemberModifiersContext>(XsRole.Modifiers));
            Assert.Same(e1.Id, o1.Context<XP.IdentifierContext>(ev1.Identifier));
            Assert.Same(e1.Type, o1.Context<XP.DatatypeContext>(ev1.Type!));
            Assert.Same(e1.end, o1.Token(ev1.Eos));
            Assert.Equal(2, e1._LineAccessors.Count);
            var la = e1._LineAccessors[1];
            Assert.Same(la, o1.Context<XP.EventLineAccessorContext>(ev1.LineAccessors[1]));
            var ola = la.XsOrigin!;
            Assert.Same(la.Key, ola.Token(ola.Red<AccessorDeclarationSyntax>().Keyword));
            Assert.Same(la.ExprList, ola.Own<XP.ExpressionListContext>(XsRole.ExpressionList));

            var e2 = events[1];
            var o2 = e2.XsOrigin!;
            var ev2 = o2.Red<EventDeclarationSyntax>();
            Assert.Same(e2.Multi, o2.Context<XP.EosContext>(ev2.Eos));
            Assert.Equal(2, e2._Accessors.Count);
            var add = e2._Accessors[0];
            var oadd = add.XsOrigin!;
            var aadd = oadd.Red<AccessorDeclarationSyntax>();
            Assert.Same(add, o2.Context<XP.EventAccessorContext>(ev2.Accessors[0]));
            Assert.Same(add.Modifiers, oadd.Own<XP.AccessorModifiersContext>(XsRole.Modifiers));
            Assert.Same(add.ExpressionBody, oadd.Context<XP.ExpressionContext>(aadd.ExpressionBody!.Expression));
            var remove = e2._Accessors[1];
            Assert.Same(remove.StmtBlk, remove.XsOrigin!.Context<XP.StatementBlockContext>(remove.XsOrigin!.Red<AccessorDeclarationSyntax>().Body!));

            var ops = All<XP.Operator_Context>(root).ToList();
            var shift = ops[0];
            var os = shift.XsOrigin!;
            var opShift = os.Red<OperatorDeclarationSyntax>();
            // >> is one token of the new tree, two of ANTLR: the operation's context is registered by it, the second '>' follows
            Assert.Same(shift.Operation, os.Context<XP.OverloadedOpsContext>(opShift.OperatorToken));
            Assert.Same(shift.Operation.Token, os.Token(opShift.OperatorToken));
            Assert.Same(shift.Gt, os.SecondToken(opShift.OperatorToken));
            Assert.Same(shift.ParamList, os.Context<XP.ParameterListContext>(opShift.ParameterList));
            Assert.Same(shift.Type, os.Context<XP.DatatypeContext>(opShift.ReturnType!));
            Assert.Same(shift.ExpressionBody, os.Context<XP.ExpressionContext>(opShift.ExpressionBody!.Expression));
            Assert.Same(shift.end, os.Context<XP.EosContext>(opShift.Eos));
            var conv = ops[1];
            var oc = conv.XsOrigin!;
            var opConv = oc.Red<OperatorDeclarationSyntax>();
            Assert.Null(conv.Operation);
            Assert.Same(conv.Conversion, oc.Context<XP.ConversionOpsContext>(opConv.OperatorToken));
            Assert.Same(conv.StmtBlk, oc.Context<XP.StatementBlockContext>(opConv.Body));
        }

        [Fact]
        public void Property_Parts()
        {
            var root = Bridge(
                "CLASS C\r\n" +
                "[System.Obsolete];\r\nPROTECTED PROPERTY A AS INT AUTO PRIVATE SET := 1\r\n" +
                "PROPERTY L AS INT GET _v SET _v := value, _w := value\r\n" +
                "PROPERTY SELF[i AS INT, j AS INT] AS INT\r\nGET => i\r\nPRIVATE SET\r\n_v := value\r\nEND SET\r\nEND PROPERTY\r\n" +
                "END CLASS\r\n");
            var props = All<XP.PropertyContext>(root).ToList();

            var auto = props[0];
            var oa = auto.XsOrigin!;
            var pa = oa.Red<PropertyDeclarationSyntax>();
            Assert.Same(auto, ((XP.ClspropertyContext)auto.Parent).XsOrigin!.Own<XP.PropertyContext>(XsRole.Node));
            Assert.Same(auto.P, oa.Token(pa.PropertyKeyword));
            Assert.Same(auto.Attributes, oa.Attributes<XP.AttributesContext>(pa.AttributeLists));
            Assert.Same(auto.Modifiers, oa.Own<XP.MemberModifiersContext>(XsRole.Modifiers));
            Assert.Same(auto.Id, oa.Context<XP.IdentifierContext>(pa.Identifier));
            Assert.Same(auto.Type, oa.Context<XP.DatatypeContext>(pa.Type!));
            Assert.Same(auto.Auto, oa.Token(pa.AutoKeyword));
            Assert.Same(auto.Initializer, oa.Context<XP.ExpressionContext>(pa.Initializer!));
            Assert.Same(auto.end, oa.Token(pa.Eos));
            var aa = auto._AutoAccessors[0];
            Assert.Same(aa, oa.Context<XP.PropertyAutoAccessorContext>(pa.LineAccessors[0]));
            Assert.Same(aa.Modifiers, aa.XsOrigin!.Own<XP.AccessorModifiersContext>(XsRole.Modifiers));

            var line = props[1];
            var ol = line.XsOrigin!;
            var pl = ol.Red<PropertyDeclarationSyntax>();
            Assert.Equal(2, line._LineAccessors.Count);
            var get = line._LineAccessors[0];
            Assert.Same(get, ol.Context<XP.PropertyLineAccessorContext>(pl.LineAccessors[0]));
            var og = get.XsOrigin!;
            // a GET line accessor has one expression, the other keys an expression list
            Assert.Same(get.Expr, og.Context<XP.ExpressionContext>(og.Red<AccessorDeclarationSyntax>().Expressions[0]!));
            var set = line._LineAccessors[1];
            Assert.Same(set.ExprList, set.XsOrigin!.Own<XP.ExpressionListContext>(XsRole.ExpressionList));
            Assert.Equal(2, set.ExprList._Exprs.Count);

            var indexer = props[2];
            var oi = indexer.XsOrigin!;
            var pi = oi.Red<PropertyDeclarationSyntax>();
            Assert.NotNull(indexer.Self);
            Assert.Same(indexer.Self, oi.Token(pi.Identifier));
            Assert.Same(indexer.ParamList, oi.Context<XP.PropertyParameterListContext>(pi.ParameterList!));
            var opl = indexer.ParamList.XsOrigin!;
            Assert.Same(indexer.ParamList._Params[1], opl.Context<XP.ParameterContext>(opl.Red<BaseParameterListSyntax>().Parameters[1]));
            Assert.Same(indexer.Multi, oi.Context<XP.EosContext>(pi.Eos));
            Assert.Equal(2, indexer._Accessors.Count);
            var getter = indexer._Accessors[0];
            var ogt = getter.XsOrigin!;
            Assert.Same(getter, oi.Context<XP.PropertyAccessorContext>(pi.Accessors[0]));
            Assert.Same(getter.ExpressionBody, ogt.Context<XP.ExpressionContext>(ogt.Red<AccessorDeclarationSyntax>().ExpressionBody!.Expression));
            Assert.Same(getter.end, ogt.Context<XP.EosContext>(ogt.Red<AccessorDeclarationSyntax>().Eos));
            var setter = indexer._Accessors[1];
            var ost = setter.XsOrigin!;
            var ast = ost.Red<AccessorDeclarationSyntax>();
            Assert.Same(setter.Modifiers, ost.Own<XP.AccessorModifiersContext>(XsRole.Modifiers));
            Assert.Same(setter.StmtBlk, ost.Context<XP.StatementBlockContext>(ast.Body!));
            // the last end of statement: after END SET
            Assert.Same(setter.end, ost.Context<XP.EosContext>(ast.End!.Eos));
        }

        [Fact]
        public void DefineGlobalDll_Parts()
        {
            var root = Bridge(
                "STATIC DEFINE cOne := 1 AS INT\r\n" +
                "[System.Obsolete];\r\nPUBLIC GLOBAL gA := 1, gB AS INT\r\n" +
                "STATIC gS AS LOGIC\r\n" +
                "STATIC _DLL FUNCTION Lstr(s AS PSZ) AS INT STRICT:Kernel32.dll.lstrlenA@4 ANSI\r\n");
            var d = All<XP.VodefineContext>(root).Single();
            var od = d.XsOrigin!;
            var dd = od.Red<DefineDeclarationSyntax>();
            Assert.Same(d.D, od.Token(dd.DefineKeyword));
            Assert.Same(d.end, od.Token(dd.Eos));
            Assert.Same(d.Modifiers, od.Own<XP.FuncprocModifiersContext>(XsRole.Modifiers));
            Assert.Same(d.Id, od.Context<XP.IdentifierContext>(dd.Identifier));
            Assert.Same(d.Expr, od.Context<XP.ExpressionContext>(dd.Value));
            Assert.Same(d.DataType, od.Context<XP.DatatypeContext>(dd.Type!));

            var globals = All<XP.VoglobalContext>(root).ToList();
            var g = globals[0];
            var og = g.XsOrigin!;
            var gd = og.Red<GlobalDeclarationSyntax>();
            Assert.Same(g.Attributes, og.Attributes<XP.AttributesContext>(gd.AttributeLists));
            Assert.Same(g.Modifiers, og.Own<XP.FuncprocModifiersContext>(XsRole.Modifiers));
            Assert.Same(g.end, og.Token(gd.Eos));
            Assert.Equal(2, g._Vars.Count);
            Assert.Same(g._Vars[1], og.Context<XP.ClassvarContext>(gd.Declarators[1]));
            // a classvar is lowered from its context
            Assert.Null(g._Vars[1].XsOrigin);
            var s = globals[1];
            var os = s.XsOrigin!;
            var sd = os.Red<GlobalDeclarationSyntax>();
            // STATIC without GLOBAL: the STATIC is the declaration's one modifier
            Assert.Null(s.Modifiers);
            Assert.Same(s.Static, os.Token(sd.Modifiers[0]));

            var dll = All<XP.VodllContext>(root).Single();
            var ol = dll.XsOrigin!;
            var ld = ol.Red<DllDeclarationSyntax>();
            Assert.Same(dll.Modifiers, ol.Own<XP.FuncprocModifiersContext>(XsRole.Modifiers));
            Assert.Same(dll.T.Token, ol.Token(ld.Keyword));
            Assert.Same(dll.Id, ol.Context<XP.IdentifierContext>(ld.Identifier));
            Assert.Same(dll.ParamList, ol.Context<XP.ParameterListContext>(ld.ParameterList!));
            Assert.Same(dll.ParamList._Params[0], ol.Context<XP.ParameterContext>(ld.ParameterList!.Parameters[0]));
            Assert.Same(dll.Type, ol.Context<XP.DatatypeContext>(ld.ReturnType!));
            // the calling convention has no node of its own: its context is registered by its token
            Assert.Same(dll.CallingConvention, ol.Context<XP.DllcallconvContext>(ld.CallingConvention));
            var t = ld.Target!;
            Assert.Same(dll.Dll.Start, ol.Token(t.DllName));
            Assert.Same(dll.Extension.Start, ol.Token(t.Extension));
            Assert.Same(dll.Entrypoint.Start, ol.Token(t.EntryPoint));
            Assert.Same(dll.Address, ol.Token(t.AddressToken));
            Assert.Same(dll.Number, ol.Token(t.Number));
            Assert.Same(dll.CharSet, ol.Token(t.CharSet));
        }

        [Fact]
        public void VoStructUnion_Parts()
        {
            var root = Bridge(
                "STATIC VOSTRUCT Geo.Rect ALIGN 4\r\n" +
                "MEMBER left AS LONG\r\nMEMBER DIM name[16] AS BYTE\r\nMEMBER p IS Point\r\n" +
                "END VOSTRUCT\r\n" +
                "UNION Value\r\nMEMBER l AS LONG\r\nMEMBER r AS REAL8\r\n");
            var s = All<XP.VostructContext>(root).Single();
            var os = s.XsOrigin!;
            var vs = os.Red<VoStructDeclarationSyntax>();
            Assert.Same(s.V, os.Token(vs.Keyword));
            Assert.Same(s.Modifiers, os.Own<XP.VotypeModifiersContext>(XsRole.Modifiers));
            Assert.Same(s.Namespace, os.Context<XP.NameDotContext>(vs.NamespacePrefix!));
            Assert.Same(s.Id, os.Context<XP.IdentifierContext>(vs.Identifier));
            Assert.Same(s.Alignment, os.Token(vs.Alignment));
            Assert.Same(s.e, os.Context<XP.EosContext>(vs.Eos));
            Assert.Equal(3, s._Members.Count);
            Assert.Same(s._Members[1], os.Context<XP.VostructmemberContext>(vs.Members[1]));

            var dim = s._Members[1];
            var od = dim.XsOrigin!;
            var md = od.Red<VoStructMemberDeclarationSyntax>();
            Assert.Same(dim.Dim, od.Token(md.DimKeyword));
            Assert.Same(dim.Id, od.Context<XP.IdentifierContext>(md.Identifier));
            // the dimensions have no node of their own: their context is registered by the bracket before them
            Assert.Same(dim.ArraySub, od.Context<XP.ArraysubContext>(md.OpenBracketToken));
            Assert.Same(dim.As, od.Token(md.AsKeyword));
            Assert.Same(dim.DataType, od.Context<XP.DatatypeContext>(md.Type!));
            var isMember = s._Members[2];
            Assert.Equal(XP.IS, isMember.As.Type);
            Assert.Same(isMember.As, isMember.XsOrigin!.Token(isMember.XsOrigin!.Red<VoStructMemberDeclarationSyntax>().AsKeyword));

            var u = All<XP.VounionContext>(root).Single();
            var ou = u.XsOrigin!;
            var vu = ou.Red<VoStructDeclarationSyntax>();
            Assert.Same(u.U, ou.Token(vu.Keyword));
            Assert.Null(u.Modifiers);
            Assert.Null(u.Namespace);
            Assert.Same(u.Id, ou.Context<XP.IdentifierContext>(vu.Identifier));
            Assert.Same(u._Members[1], ou.Context<XP.VostructmemberContext>(vu.Members[1]));
        }

        [Fact]
        public void Literals_Value()
        {
            // two equal literals (one green node) are two occurrences; a literal's value context is built from the literal node
            var root = Bridge(
                "#xtranslate MKDT(<y>,<m>,<d>) => {^<y>-<m>-<d>}\r\n" +
                "FUNCTION F() AS VOID\r\n? 1, 1, MKDT(2021,3,4), LONGINT\r\n");
            var lits = All<XP.LiteralExpressionContext>(root).ToList();
            Assert.Equal(2, lits.Count);
            foreach (var lit in lits)
            {
                var o = lit.XsOrigin!;
                Assert.Same(lit.Literal, o.Own<XP.LiteralValueContext>(XsRole.Value));
                Assert.Same(o, lit.Literal.XsOrigin);
                Assert.Same(lit.Literal.Token, o.Token(o.Red<LiteralExpressionSyntax>().Token));
            }
            Assert.NotSame(lits[0].Literal.Token, lits[1].Literal.Token);

            var pl = All<XP.ParserLiteralExpressionContext>(root).Single();
            var op = pl.XsOrigin!;
            Assert.Same(pl.Literal, op.Own<XP.ParserLiteralValueContext>(XsRole.Value));
            var tokens = op.Red<ParserLiteralExpressionSyntax>().Tokens;
            Assert.Same(pl.Literal.Year, op.Token(tokens[2]));
            Assert.Same(pl.Literal.Day, op.Token(tokens[6]));
            Assert.Same(pl.Literal.Stop, op.Token(tokens[tokens.Count - 1]));

            var utn = All<XP.UsualTypeNameExpressionContext>(root).Single();
            var ou = utn.XsOrigin!;
            Assert.Same(utn.Name, ou.Own<XP.UsualTypeNameContext>(XsRole.Value));
            Assert.Same(utn.Name.NativeType.Token, ou.Token(ou.Red<LanguageService.CodeAnalysis.SyntaxNode>().GetFirstToken()));
        }

        [Fact]
        public void Operators_Parts()
        {
            // the operands of an operator are its node's children; equal operands (one green node) are two occurrences
            var root = Bridge("FUNCTION F(n AS INT) AS VOID\r\nn := n + n >> -n++\r\n? (n, (n))\r\n");
            var asg = All<XP.AssignmentExpressionContext>(root).Single();
            var oa = asg.XsOrigin!;
            var a = oa.Red<AssignmentExpressionSyntax>();
            Assert.Same(asg.Left, oa.Context<XP.ExpressionContext>(a.Left));
            Assert.Same(asg.Op, oa.Token(a.OperatorToken));
            Assert.Same(asg.Right, oa.Context<XP.ExpressionContext>(a.Right));

            var bins = All<XP.BinaryExpressionContext>(root).ToList();
            Assert.Equal(2, bins.Count);
            var shift = bins.Single(b => b.Gt != null);
            var os = shift.XsOrigin!;
            var s = os.Red<BinaryExpressionSyntax>();
            Assert.Same(shift.Left, os.Context<XP.ExpressionContext>(s.Left));
            Assert.Same(shift.Op, os.Token(s.OperatorToken));
            Assert.Same(shift.Gt, os.SecondToken(s.OperatorToken));
            Assert.Same(shift.Right, os.Context<XP.ExpressionContext>(s.Right));
            var add = bins.Single(b => b.Gt == null);
            var ob = add.XsOrigin!;
            var b2 = ob.Red<BinaryExpressionSyntax>();
            Assert.Same(add.Left, ob.Context<XP.ExpressionContext>(b2.Left));
            Assert.Same(add.Right, ob.Context<XP.ExpressionContext>(b2.Right));
            Assert.NotSame(add.Left, add.Right);

            var pre = All<XP.PrefixExpressionContext>(root).Single();
            var op = pre.XsOrigin!;
            Assert.Same(pre.Op, op.Token(op.Red<UnaryExpressionSyntax>().OperatorToken));
            Assert.Same(pre.Expr, op.Context<XP.ExpressionContext>(op.Red<UnaryExpressionSyntax>().Operand));
            var post = All<XP.PostfixExpressionContext>(root).Single();
            var oq = post.XsOrigin!;
            Assert.Same(post.Op, oq.Token(oq.Red<PostfixUnaryExpressionSyntax>().OperatorToken));
            Assert.Same(post.Expr, oq.Context<XP.ExpressionContext>(oq.Red<PostfixUnaryExpressionSyntax>().Operand));

            var parens = All<XP.ParenExpressionContext>(root).ToList();
            Assert.Equal(2, parens.Count);
            foreach (var paren in parens)
            {
                var exprs = paren.XsOrigin!.Red<ParenthesizedExpressionSyntax>().Expressions;
                Assert.Equal(paren._Exprs.Count, exprs.Count);
                for (int i = 0; i < exprs.Count; i++)
                {
                    Assert.Same(paren._Exprs[i], paren.XsOrigin.Context<XP.ExpressionContext>(exprs[i]));
                }
            }
        }

        [Fact]
        public void Chain_CountedChild()
        {
            // the inner operator of a + b >> c is counted first; the outer one skips it, and a token inside it is still found
            var bins = All<XP.BinaryExpressionContext>(Bridge("FUNCTION F(n AS INT) AS VOID\r\n? n + n >> n\r\n")).ToList();
            var outer = bins.Single(b => b.Left is XP.BinaryExpressionContext);
            var inner = (XP.BinaryExpressionContext)outer.Left;
            var oi = inner.XsOrigin!;
            Assert.Same(inner.Op, oi.Token(oi.Red<BinaryExpressionSyntax>().OperatorToken));
            var oo = outer.XsOrigin!;
            var red = oo.Red<BinaryExpressionSyntax>();
            Assert.Same(inner, oo.Context<XP.ExpressionContext>(red.Left));
            Assert.Same(outer.Op, oo.Token(red.OperatorToken));
            Assert.Same(outer.Gt, oo.SecondToken(red.OperatorToken));
            Assert.Same(outer.Right, oo.Context<XP.ExpressionContext>(red.Right));
            var innerRed = (BinaryExpressionSyntax)red.Left;
            Assert.Same(inner.Op, oo.Token(innerRed.OperatorToken));
            Assert.Same(inner.Right, oo.Context<XP.ExpressionContext>(innerRed.Right));
        }

        [Fact]
        public void Await_Operand()
        {
            var aw = All<XP.AwaitExpressionContext>(Bridge(
                "ASYNC FUNCTION F() AS System.Threading.Tasks.Task\r\nAWAIT System.Threading.Tasks.Task.Delay(1)\r\n", "Core")).Single();
            var o = aw.XsOrigin!;
            Assert.Same(aw.Expr, o.Context<XP.ExpressionContext>(o.Red<AwaitExpressionSyntax>().Expression));
        }

        [Fact]
        public void MemberAccess_Parts()
        {
            // o:Name:Length holds o:Name; :Name in a WITH block has no expression
            var root = Bridge("FUNCTION F(o AS OBJECT) AS VOID\r\n? o:Name:Length, o:Name\r\nWITH o\r\n? :Name\r\nEND WITH\r\n");
            var accesses = All<XP.AccessMemberContext>(root).ToList();
            Assert.Equal(4, accesses.Count);
            foreach (var am in accesses)
            {
                var o = am.XsOrigin!;
                if (am.Expr == null)
                {
                    var im = o.Red<ImplicitMemberAccessExpressionSyntax>();
                    Assert.Same(am.Op, o.Token(im.OperatorToken));
                    Assert.Same(am.Name, o.Context<XP.SimpleNameContext>(im.Name));
                }
                else
                {
                    var m = o.Red<MemberAccessExpressionSyntax>();
                    Assert.Same(am.Expr, o.Context<XP.ExpressionContext>(m.Expression));
                    Assert.Same(am.Op, o.Token(m.OperatorToken));
                    Assert.Same(am.Name, o.Context<XP.SimpleNameContext>(m.Name));
                }
            }
        }

        [Fact]
        public void AccessMemberLate_Parts()
        {
            var lates = All<XP.AccessMemberLateContext>(Bridge("FUNCTION F(u AS USUAL, c AS STRING) AS VOID\r\n? u:&c, u:&(c + c)\r\n")).ToList();
            Assert.Equal(2, lates.Count);
            foreach (var late in lates)
            {
                var o = late.XsOrigin!;
                var m = o.Red<MemberAccessExpressionSyntax>();
                var amp = (UnaryExpressionSyntax)m.Name;
                Assert.Same(late.Left, o.Context<XP.ExpressionContext>(m.Expression));
                Assert.Same(late.Op, o.Token(m.OperatorToken));
                if (late.Name != null)
                {
                    Assert.Same(late.Name, o.Context<XP.IdentifierNameContext>(((NameExpressionSyntax)amp.Operand).Identifier));
                }
                else
                {
                    Assert.Same(late.Right, o.Context<XP.ExpressionContext>(((ParenthesizedExpressionSyntax)amp.Operand).Expressions[0]));
                }
            }
        }

        [Fact]
        public void ElementAccess_Parts()
        {
            // a[1] has one argument, which is its own node; a[a[1], 2] has a list
            var accesses = All<XP.ArrayAccessContext>(Bridge("FUNCTION F(a AS ARRAY) AS VOID\r\n? a[a[1], 2]\r\n")).ToList();
            Assert.Equal(2, accesses.Count);
            foreach (var acc in accesses)
            {
                var o = acc.XsOrigin!;
                var ea = o.Red<ElementAccessExpressionSyntax>();
                Assert.Same(acc.Expr, o.Context<XP.ExpressionContext>(ea.Expression));
                Assert.Same(acc.ArgList, o.Context<XP.BracketedArgumentListContext>(ea.Arguments[0], XsRole.Arguments));
                var ol = acc.ArgList.XsOrigin!;
                var args = ol.Items<ArgumentSyntax>().ToList();
                Assert.Equal(acc.ArgList._Args.Count, args.Count);
                for (int i = 0; i < args.Count; i++)
                {
                    var ua = acc.ArgList._Args[i];
                    Assert.Same(ua, ol.Context<XP.UnnamedArgumentContext>(args[i]));
                    Assert.Same(ua.Expr, ua.XsOrigin!.Context<XP.ExpressionContext>(ua.XsOrigin.Red<ArgumentSyntax>().Expression!));
                }
            }
        }

        [Fact]
        public void Arguments_Parts()
        {
            // an omitted argument, REF, OUT VAR, OUT id AS type and OUT NULL; an empty list has no node and no origin
            var root = Bridge("FUNCTION F(n AS INT) AS VOID\r\nG(1, , REF n, OUT VAR v, OUT x AS INT, OUT NULL)\r\nG()\r\n");
            var lists = All<XP.ArgumentListContext>(root).ToList();
            Assert.Equal(2, lists.Count);
            Assert.Null(lists[1].XsOrigin);
            var o = lists[0].XsOrigin!;
            var args = o.Items<ArgumentSyntax>().ToList();
            Assert.Equal(6, args.Count);
            Assert.Equal(6, lists[0]._Args.Count);
            for (int i = 0; i < args.Count; i++)
            {
                var na = lists[0]._Args[i];
                Assert.Same(na, o.Context<XP.NamedArgumentContext>(args[i]));
                var oa = na.XsOrigin!;
                var arg = oa.Red<ArgumentSyntax>();
                Assert.Same(na.RefOut, oa.Token(arg.RefKindKeyword));
                if (na.Id != null)
                {
                    Assert.Same(na.Id, oa.Context<XP.VaridentifierContext>(arg.Identifier));
                    Assert.Same(na.Type, arg.Type == null || na.Var != null ? null : oa.Context<XP.DatatypeContext>(arg.Type));
                }
                else if (na.Null != null)
                {
                    Assert.Same(na.Null, oa.Token(((LiteralExpressionSyntax)arg.Expression!).Token));
                }
                else
                {
                    Assert.Same(na.Expr, oa.ContextOpt<XP.ExpressionContext>(arg.Expression));
                }
            }
            Assert.Null(lists[0]._Args[1].Expr);
            Assert.NotNull(lists[0]._Args[3].Var);
            Assert.NotNull(lists[0]._Args[4].Type);
            Assert.NotNull(lists[0]._Args[5].Null);
        }

        [Fact]
        public void MethodCall_Parts()
        {
            // the argument list is keyed by the call, also when it is empty and has no node of its own
            var calls = All<XP.MethodCallContext>(Bridge("FUNCTION F(o AS OBJECT) AS VOID\r\nG(1, H())\r\nG()\r\no:M(2)\r\n")).ToList();
            Assert.Equal(4, calls.Count);
            foreach (var call in calls)
            {
                var o = call.XsOrigin!;
                var inv = o.Red<InvocationExpressionSyntax>();
                Assert.Same(call.Expr, o.Context<XP.ExpressionContext>(inv.Expression));
                Assert.Same(call.ArgList, o.Own<XP.ArgumentListContext>(XsRole.CallArguments));
                Assert.Equal(inv.Arguments.Count == 0, call.ArgList.XsOrigin == null);
            }
            Assert.IsType<XP.AccessMemberContext>(calls[3].Expr);
        }

        [Fact]
        public void XFunction_Parts()
        {
            // in VO, ARRAY(...) and DATETIME(...) are method calls, as in the ANTLR tree; DATE(...) is an xFunctionExpression
            var tree = Bridge("FUNCTION F() AS VOID\r\n? ARRAY(3), DATE(), DATE(2020, 1, 1), DATE(737000), DATETIME(2020, 1, 2, 3, 4, 5)\r\n");
            var calls = All<XP.XFunctionExpressionContext>(tree).ToList();
            Assert.Equal(3, calls.Count);
            foreach (var call in calls)
            {
                var o = call.XsOrigin!;
                var inv = o.Red<InvocationExpressionSyntax>();
                Assert.Equal(XP.DATE, call.XFunc.Token.Type);
                Assert.Same(call.XFunc.Token, o.Token(((NameExpressionSyntax)inv.Expression).Identifier));
                Assert.Same(call.ArgList, o.Own<XP.ArgumentListContext>(XsRole.CallArguments));
                Assert.Equal(inv.Arguments.Count == 0, call.ArgList.XsOrigin == null);
            }
            Assert.Null(calls[0].ArgList.XsOrigin);
            Assert.Equal(2, All<XP.MethodCallContext>(tree).Count());
        }

        [Fact]
        public void CondAccess_Parts()
        {
            var tree = Bridge("FUNCTION F(o AS OBJECT) AS VOID\r\n? o?:Name, o?:M(1, 2):N, o?:A[1]?:B, o?:C?:D()\r\n");
            var conds = All<XP.CondAccessExprContext>(tree).ToList();
            Assert.Equal(4, conds.Count);
            foreach (var c in conds)
            {
                var o = c.XsOrigin!;
                var ca = o.Red<ConditionalAccessExpressionSyntax>();
                Assert.Same(c.Left, o.Context<XP.ExpressionContext>(ca.Expression));
                Assert.Same(c.Right, o.Context<XP.BoundExpressionContext>(ca.WhenNotNull));
            }
            foreach (var c in All<XP.BoundCondAccessExprContext>(tree))
            {
                var o = c.XsOrigin!;
                var ca = o.Red<ConditionalAccessExpressionSyntax>();
                Assert.Same(c.Left, o.Context<XP.BoundExpressionContext>(ca.Expression));
                Assert.Same(c.Right, o.Context<XP.BoundExpressionContext>(ca.WhenNotNull));
            }
            foreach (var b in All<XP.BindMemberAccessContext>(tree))
            {
                var o = b.XsOrigin!;
                Assert.Same(b.Name, o.Context<XP.SimpleNameContext>(o.Red<MemberBindingExpressionSyntax>().Name));
            }
            var members = All<XP.BoundAccessMemberContext>(tree).ToList();
            Assert.NotEmpty(members);
            foreach (var m in members)
            {
                var o = m.XsOrigin!;
                var ma = o.Red<MemberAccessExpressionSyntax>();
                Assert.Same(m.Expr, o.Context<XP.BoundExpressionContext>(ma.Expression));
                Assert.Same(m.Name, o.Context<XP.SimpleNameContext>(ma.Name));
            }
            var call = All<XP.BoundMethodCallContext>(tree).First();
            var oc = call.XsOrigin!;
            Assert.Same(call.Expr, oc.Context<XP.BoundExpressionContext>(oc.Red<InvocationExpressionSyntax>().Expression));
            Assert.Same(call.ArgList, oc.Own<XP.ArgumentListContext>(XsRole.CallArguments));
            Assert.Null(All<XP.BoundMethodCallContext>(tree).Last().ArgList.XsOrigin);
            var access = All<XP.BoundArrayAccessContext>(tree).Single();
            var oa = access.XsOrigin!;
            var ea = oa.Red<ElementAccessExpressionSyntax>();
            Assert.Same(access.Expr, oa.Context<XP.BoundExpressionContext>(ea.Expression));
            Assert.Same(access.ArgList, oa.Context<XP.BracketedArgumentListContext>(ea.Arguments[0], XsRole.Arguments));
            Assert.Equal(2, All<XP.BoundCondAccessExprContext>(tree).Count());
        }

        [Fact]
        public void CondAccess_ElementBinding_Parts()
        {
            // Core: in the other dialects [1] behind the ? is a string
            var tree = Bridge("FUNCTION F(o AS OBJECT) AS VOID\r\n? o?[1], o?[2, 3]:N\r\n", "Core");
            var bindings = All<XP.BindArrayAccessContext>(tree).ToList();
            Assert.Equal(new[] { 1, 2 }, bindings.Select(b => b.ArgList._Args.Count));
            foreach (var b in bindings)
            {
                var o = b.XsOrigin!;
                Assert.Same(b.ArgList.XsNode, o.Node(o.Red<ElementBindingExpressionSyntax>().Arguments[0], XsRole.Arguments));
            }
        }

        [Fact]
        public void Iif_Parts()
        {
            // the iifExpression and its iif are both built from the invocation node; omitted expressions have no context
            var tree = Bridge("FUNCTION F(n AS INT) AS VOID\r\n? IIF(n > 1, 2, 3), IF(n > 1, , 3), IIF(n > 1, 2, )\r\n");
            var iifs = All<XP.IifExpressionContext>(tree).ToList();
            Assert.Equal(3, iifs.Count);
            foreach (var e in iifs)
            {
                var o = e.XsOrigin!;
                var args = o.Red<InvocationExpressionSyntax>().Arguments;
                Assert.Same(e.Expr, o.Own<XP.IifContext>(XsRole.Value));
                Assert.Same(o, e.Expr.XsOrigin);
                Assert.Same(e.Expr.Cond, o.Context<XP.ExpressionContext>(args[0].Expression!));
                Assert.Same(e.Expr.TrueExpr, o.ContextOpt<XP.ExpressionContext>(args[1].Expression));
                Assert.Same(e.Expr.FalseExpr, o.ContextOpt<XP.ExpressionContext>(args[2].Expression));
            }
            Assert.Null(iifs[1].Expr.TrueExpr);
            Assert.Null(iifs[2].Expr.FalseExpr);
        }

        [Fact]
        public void Casts_Parts()
        {
            var tree = Bridge("FUNCTION F(o AS OBJECT, n AS INT) AS VOID\r\n? (BYTE) n, o IS STRING, o IS NOT NULL, o ASTYPE STRING, STACKALLOC <INT>{1}\r\nIF o IS NOT STRING VAR s\r\nENDIF\r\n");
            var cast = All<XP.TypeCastContext>(tree).Single();
            var c = cast.XsOrigin!.Red<CastExpressionSyntax>();
            Assert.Same(cast.Type, cast.XsOrigin.Context<XP.DatatypeContext>(c.Type));
            Assert.Same(cast.Expr, cast.XsOrigin.Context<XP.ExpressionContext>(c.Expression));
            var checks = All<XP.TypeCheckExpressionContext>(tree).ToList();
            Assert.Equal(4, checks.Count);
            foreach (var t in checks)
            {
                var o = t.XsOrigin!;
                if (o.Red<ExpressionSyntax>() is AsTypeExpressionSyntax at)
                {
                    Assert.Same(t.Op, o.Token(at.AsTypeKeyword));
                    Assert.Same(t.Type, o.Context<XP.DatatypeContext>(at.Type));
                    Assert.Same(t.Expr, o.Context<XP.ExpressionContext>(at.Expression));
                    continue;
                }
                var ip = o.Red<IsPatternExpressionSyntax>();
                Assert.Same(t.Op, o.Token(ip.IsKeyword));
                Assert.Same(t.Not, o.Token(ip.NotKeyword));
                Assert.Same(t.Null, o.Token(ip.NullKeyword));
                Assert.Same(t.Type, t.Null != null ? null : o.Context<XP.DatatypeContext>(ip.Type!));
                Assert.Same(t.Id, o.Token(ip.VarKeyword) != null ? o.Context<XP.VaridentifierContext>(ip.Designation) : null);
                Assert.Same(t.Expr, o.Context<XP.ExpressionContext>(ip.Expression));
            }
            Assert.NotNull(checks[3].Id);
            Assert.NotNull(checks[3].Not);
            var sa = All<XP.StackAllocExpressionContext>(tree).Single();
            Assert.Same(sa.Expr, sa.XsOrigin!.Context<XP.ExpressionContext>(sa.XsOrigin.Red<StackAllocExpressionSyntax>().Expression));
        }

        [Fact]
        public void DefaultAndNull_Parts()
        {
            // the keyword of NULL(type) is a literal in the new tree, that of DEFAULT(type) a name
            var tree = Bridge("FUNCTION F() AS VOID\r\n? NULL(INT), NULL(), DEFAULT(INT?), DEFAULT()\r\nRETURN\r\n");
            var defs = All<XP.DefaultExpressionContext>(tree).ToList();
            Assert.Equal(4, defs.Count);
            foreach (var d in defs)
            {
                var (keyword, type) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationCore.TypeArgumentParts(d.XsOrigin!);
                Assert.Same(d.Key, keyword);
                Assert.Same(d.Type, type);
            }
            Assert.NotNull(defs[0].Type);
            Assert.Null(defs[1].Type);
        }

        [Fact]
        public void Conversions_Parts()
        {
            // conversion and cast calls, CHECKED, TYPEOF, SIZEOF and DEFAULT are built from the invocation node; the type of a
            // conversion is keyed by its keyword token, that of __CastClass by the first argument's token
            var tree = Bridge("FUNCTION F(u AS USUAL, n AS INT) AS VOID\r\n? CHECKED(n + 1), TYPEOF(INT), SIZEOF(INT), DEFAULT(INT), DEFAULT(), INT(u), PSZ(u), DWORD(_CAST, n), __CastClass(USUAL, u), PTR(INT, n)\r\n");
            static LanguageService.CodeAnalysis.SeparatedSyntaxList<ArgumentSyntax> Args(XSharpParserRuleContext c) => c.XsOrigin!.Red<InvocationExpressionSyntax>().Arguments;
            static LanguageService.CodeAnalysis.SyntaxToken Keyword(XSharpParserRuleContext c) => ((NameExpressionSyntax)c.XsOrigin!.Red<InvocationExpressionSyntax>().Expression).Identifier;
            var ch = All<XP.CheckedExpressionContext>(tree).Single();
            Assert.Same(ch.ch, ch.XsOrigin!.Token(Keyword(ch)));
            Assert.Same(ch.Expr, ch.XsOrigin.Context<XP.ExpressionContext>(Args(ch)[0].Expression!));
            var tof = All<XP.TypeOfExpressionContext>(tree).Single();
            Assert.Same(tof.Type, tof.XsOrigin!.Context<XP.DatatypeContext>(Args(tof)[0].Expression!));
            var sof = All<XP.SizeOfExpressionContext>(tree).Single();
            Assert.Same(sof.Type, sof.XsOrigin!.Context<XP.DatatypeContext>(Args(sof)[0].Expression!));
            var defs = All<XP.DefaultExpressionContext>(tree).ToList();
            Assert.Equal(2, defs.Count);
            Assert.Same(defs[0].Key, defs[0].XsOrigin!.Token(Keyword(defs[0])));
            Assert.Same(defs[0].Type, defs[0].XsOrigin!.Context<XP.DatatypeContext>(Args(defs[0])[0].Expression!));
            Assert.Null(defs[1].Type);
            Assert.Equal(0, Args(defs[1]).Count);
            var convs = All<XP.VoConversionExpressionContext>(tree).ToList();
            Assert.Equal(2, convs.Count);
            foreach (var v in convs)
            {
                var type = v.XsOrigin!.Context<XSharpParserRuleContext>(Keyword(v));
                Assert.Same(v.Type ?? (XSharpParserRuleContext)v.XType, type);
                Assert.Same(v.Expr, v.XsOrigin.Context<XP.ExpressionContext>(Args(v)[0].Expression!));
            }
            Assert.NotNull(convs[0].Type);
            Assert.NotNull(convs[1].XType);
            var casts = All<XP.VoCastExpressionContext>(tree).ToList();
            Assert.Equal(2, casts.Count);
            Assert.Same(casts[0].Type, casts[0].XsOrigin!.Context<XSharpParserRuleContext>(Keyword(casts[0])));
            Assert.Same(casts[1].XType, casts[1].XsOrigin!.Context<XSharpParserRuleContext>(((NameExpressionSyntax)Args(casts[1])[0].Expression!).Identifier));
            foreach (var v in casts)
            {
                Assert.Same(v.Expr, v.XsOrigin!.Context<XP.ExpressionContext>(Args(v)[1].Expression!));
            }
            var ptr = All<XP.VoCastPtrExpressionContext>(tree).Single();
            Assert.Same(ptr.Type, ptr.XsOrigin!.Context<XP.DatatypeContext>(Args(ptr)[0].Expression!));
            Assert.Same(ptr.Expr, ptr.XsOrigin.Context<XP.ExpressionContext>(Args(ptr)[1].Expression!));
        }

        /// <summary>A macro of the full macro compiler: the codeblock or the codeblock body, from the macro node.</summary>
        [Theory]
        [InlineData("{|a| a + 1}", true)]
        [InlineData("{ x => x }", true)]
        [InlineData("1 + 2", false)]
        [InlineData("a := 1, a + 1", false)]
        [InlineData("{|| 1} + 2", false)]
        public void MacroScript_Parts(string text, bool isCodeblock)
        {
            var fe = FrontEnd.Run(text, "macro.prg", ParserMacroScriptTests.MacroOptions());
            Assert.False(fe.NewError);
            var macro = Assert.IsType<XP.MacroScriptContext>(CompilerBridge.TryParse(fe.Tokens, fe.Options, new List<PragmaOption>(), out var reason, out _));
            Assert.NotNull(macro.XsOrigin);
            var (cbExpr, code) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationCore.MacroScriptParts(macro);
            Assert.Same(macro.CbExpr, cbExpr);
            Assert.Same(macro.Code, code);
            Assert.Equal(isCodeblock, cbExpr != null);
            Assert.Equal(isCodeblock, code == null);
            Assert.NotNull(isCodeblock ? cbExpr!.XsOrigin : code!.XsOrigin);

            // the same parts from the context alone (the ANTLR path)
            var antlr = (XP.MacroScriptContext)fe.AntlrTree!;
            var (antlrCb, antlrCode) = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationCore.MacroScriptParts(antlr);
            Assert.Same(antlr.CbExpr, antlrCb);
            Assert.Same(antlr.Code, antlrCode);
        }

        [Fact]
        public void CodeblocksAndLambdas_Parts()
        {
            // the parameter list and the body have no node of their own: registered by the codeblock, lambda or anonymous method
            var tree = Bridge(("FUNCTION F() AS VOID\n" +
                "? {|a, b| a, , b}, {|| 1}, {|| => 2}, { x AS INT, y REF STRING => x }, { => }, DELEGATE(z AS INT) { z }, DELEGATE {\n" +
                "RETURN\n" +
                "}\n").Replace("\n", "\r\n"));
            var primaries = All<XP.CodeblockExpressionContext>(tree).ToList();
            Assert.Equal(7, primaries.Count);
            foreach (var p in primaries)
            {
                Assert.Same((XSharpParserRuleContext?)p.CbExpr ?? p.AnoExpr, p.XsOrigin!.Own<XSharpParserRuleContext>(XsRole.Value));
                var o = p.XsOrigin;
                var code = p.CbExpr != null ? p.CbExpr.Code : p.AnoExpr.Code;
                Assert.Same(code, o.Own<XP.CodeblockCodeContext>(XsRole.Code));
                Assert.NotNull(code.XsOrigin);
            }

            // {|a, b| a, , b}: names, an expression list with an omitted element
            var names = primaries[0].CbExpr;
            var no = names.XsOrigin!;
            var cb = no.Red<CodeblockExpressionSyntax>();
            Assert.Same(names.P1, no.Token(cb.OpenPipeToken));
            Assert.Same(names.P2, no.Token(cb.ClosePipeToken));
            Assert.Null(names.lambda);
            Assert.Same(names.LambdaParamList, no.Own<XP.LambdaParameterListContext>(XsRole.LambdaParameters));
            var ids = names.LambdaParamList.ImplicitParams;
            Assert.Same(ids, names.LambdaParamList.XsOrigin!.Own<XSharpParserRuleContext>(XsRole.ParameterList));
            Assert.Equal(2, ids._Ids.Count);
            for (int i = 0; i < 2; i++)
            {
                Assert.Same(ids._Ids[i], ids.XsOrigin!.Context<XP.IdentifierContext>(cb.Parameters[i].Identifier));
            }
            var list = names.Code.ExprList;
            Assert.Same(list, names.Code.XsOrigin!.Own<XP.CodeblockExprListContext>(XsRole.ExpressionList));
            Assert.Equal(3, cb.Expressions.Count);
            Assert.Same(Assert.Single(list._Exprs), list.XsOrigin!.Context<XP.ExpressionContext>(cb.Expressions[0]));
            Assert.Same(list.ReturnExpr, list.XsOrigin.Context<XP.ExpressionContext>(cb.Expressions[2]));

            // {|| 1} and {|| => 2}: the two pipes are one token
            foreach (var c in new[] { primaries[1].CbExpr, primaries[2].CbExpr })
            {
                var o = c.XsOrigin!;
                var node = o.Red<CodeblockExpressionSyntax>();
                Assert.Same(c.Or, o.Token(node.OpenPipeToken));
                Assert.Null(c.LambdaParamList);
                Assert.Same(c.lambda, o.Token(node.ArrowToken));
                Assert.Same(c.Code.Expr, c.Code.XsOrigin!.Context<XP.ExpressionContext>(node.Expressions[0]));
            }
            Assert.Null(primaries[1].CbExpr.lambda);
            Assert.NotNull(primaries[2].CbExpr.lambda);

            // typed parameters of a lambda and of an anonymous method
            var lambda = primaries[3].CbExpr;
            Assert.Same(lambda.lambda, lambda.XsOrigin!.Token(lambda.XsOrigin.Red<LambdaExpressionSyntax>().ArrowToken));
            var typed = lambda.LambdaParamList.ExplicitParams;
            Assert.Same(typed, lambda.LambdaParamList.XsOrigin!.Own<XSharpParserRuleContext>(XsRole.ParameterList));
            Assert.Equal(2, typed._Params.Count);
            var ano = primaries[5].AnoExpr;
            Assert.Same(ano.ParamList, ano.XsOrigin!.Own<XP.ExplicitAnonymousFunctionParamListContext>(XsRole.ParameterList));
            Assert.Same(ano.Delegate, ano.XsOrigin.Token(ano.XsOrigin.Red<AnonymousMethodExpressionSyntax>().DelegateKeyword));
            foreach (var (param, node, owner) in new[]
            {
                (typed._Params[0], lambda.XsOrigin.Red<LambdaExpressionSyntax>().Parameters[0], typed),
                (typed._Params[1], lambda.XsOrigin.Red<LambdaExpressionSyntax>().Parameters[1], typed),
                (ano.ParamList._Params[0], ano.XsOrigin.Red<AnonymousMethodExpressionSyntax>().Parameters[0], ano.ParamList),
            })
            {
                Assert.Same(param, owner.XsOrigin!.Context<XP.ExplicitAnonymousFunctionParameterContext>(node));
                var o = param.XsOrigin!;
                var p = o.Red<LambdaParameterSyntax>();
                var mod = o.Token(p.AsKeyword) != null ? p.AsKeyword : p.Modifier;
                Assert.Same(param.Id, o.Context<XP.IdentifierContext>(p.Identifier));
                Assert.Same(param.Mod, o.Context<XP.ParameterDeclModsContext>(mod));
                Assert.Same(param.Mod._Tokens[0], param.Mod.XsOrigin!.Token(mod));
                Assert.Same(param.Type, o.Context<XP.DatatypeContext>(p.Type!));
            }

            // an empty body and a statement block
            Assert.Null(primaries[4].CbExpr.Code.Expr);
            Assert.Empty(primaries[4].XsOrigin!.Red<LambdaExpressionSyntax>().Expressions);
            var block = primaries[6].AnoExpr;
            Assert.Null(block.ParamList);
            Assert.Same(block.Code.StmtBlk, block.Code.XsOrigin!.Context<XP.StatementBlockContext>(block.XsOrigin!.Red<AnonymousMethodExpressionSyntax>().Block!));
        }

        [Fact]
        public void Queries_Parts()
        {
            var tree = Bridge(("FUNCTION F() AS VOID\n" +
                "VAR q := FROM a AS INT IN l FROM b IN l LET c := a WHERE c JOIN d AS INT IN l ON a EQUALS d INTO e JOIN h IN l ON a EQUALS h " +
                "ORDERBY a DESCENDING, b GROUP a BY b INTO g SELECT g\n").Replace("\n", "\r\n"));
            var primary = Assert.Single(All<XP.QueryExpressionContext>(tree));
            var query = primary.Query;
            Assert.Same(query, primary.XsOrigin!.Own<XP.LinqQueryContext>(XsRole.Value));
            var qo = query.XsOrigin!;
            var node = qo.Red<QueryExpressionSyntax>();
            Assert.Same(query.From, qo.Context<XP.FromClauseContext>(node.FromClause));
            Assert.Same(query.Body, qo.Context<XP.QueryBodyContext>(node.Body));

            var fo = query.From.XsOrigin!;
            var from = fo.Red<FromClauseSyntax>();
            Assert.Same(query.From.Id, fo.Context<XP.IdentifierContext>(from.Identifier));
            Assert.Same(query.From.Type, fo.Context<XP.TypeNameContext>(from.Type!));
            Assert.Same(query.From.Expr, fo.Context<XP.ExpressionContext>(from.Expression));

            var bo = query.Body.XsOrigin!;
            var body = bo.Red<QueryBodySyntax>();
            Assert.Equal(6, body.Clauses.Count);
            Assert.Equal(6, query.Body._Bodyclauses.Count);

            // a FROM clause of the body: the fromBodyClause and the fromClause inside are built from the same node
            var bodyFrom = Assert.IsType<XP.FromBodyClauseContext>(query.Body._Bodyclauses[0]);
            Assert.Same(bodyFrom, bo.Context<XP.QueryBodyClauseContext>(body.Clauses[0], XsRole.Member));
            Assert.Same(bodyFrom.From, bo.Context<XP.FromClauseContext>(body.Clauses[0]));
            Assert.Same(bodyFrom.From, bodyFrom.XsOrigin!.Own<XP.FromClauseContext>(XsRole.Node));
            for (int i = 1; i < 6; i++)
            {
                Assert.Same(query.Body._Bodyclauses[i], bo.Context<XP.QueryBodyClauseContext>(body.Clauses[i]));
            }

            var let = (XP.LetClauseContext)query.Body._Bodyclauses[1];
            var l = let.XsOrigin!.Red<LetClauseSyntax>();
            Assert.Same(let.Id, let.XsOrigin.Context<XP.IdentifierContext>(l.Identifier));
            Assert.Same(let.Expr, let.XsOrigin.Context<XP.ExpressionContext>(l.Expression));

            var where = (XP.WhereClauseContext)query.Body._Bodyclauses[2];
            var w = where.XsOrigin!.Red<WhereClauseSyntax>();
            Assert.Same(where.W, where.XsOrigin.Token(w.WhereKeyword));
            Assert.Same(where.Expr, where.XsOrigin.Context<XP.ExpressionContext>(w.Condition));

            var join = (XP.JoinClauseContext)query.Body._Bodyclauses[3];
            var jo = join.XsOrigin!;
            var j = jo.Red<JoinClauseSyntax>();
            Assert.Same(join.J, jo.Token(j.JoinKeyword));
            Assert.Same(join.I, jo.Token(j.InKeyword));
            Assert.Same(join.O, jo.Token(j.OnKeyword));
            Assert.Same(join.E, jo.Token(j.EqualsKeyword));
            Assert.Same(join.Id, jo.Context<XP.IdentifierContext>(j.Identifier));
            Assert.Same(join.Type, jo.Context<XP.TypeNameContext>(j.Type!));
            Assert.Same(join.Expr, jo.Context<XP.ExpressionContext>(j.InExpression));
            Assert.Same(join.OnExpr, jo.Context<XP.ExpressionContext>(j.LeftExpression));
            Assert.Same(join.EqExpr, jo.Context<XP.ExpressionContext>(j.RightExpression));

            // the INTO part has no node of its own: registered by its keyword, lowered from the join
            Assert.Same(join.Into, jo.Context<XP.JoinIntoClauseContext>(j.IntoKeyword));
            Assert.Same(join.Into.I, join.Into.XsOrigin!.Token(j.IntoKeyword));
            Assert.Same(join.Into.Id, join.Into.XsOrigin.Context<XP.IdentifierContext>(j.IntoIdentifier));
            var plain = (XP.JoinClauseContext)query.Body._Bodyclauses[4];
            Assert.Null(plain.Into);
            Assert.Null(plain.XsOrigin!.Token(plain.XsOrigin.Red<JoinClauseSyntax>().IntoKeyword));

            var orderBy = (XP.OrderbyClauseContext)query.Body._Bodyclauses[5];
            var ob = orderBy.XsOrigin!.Red<OrderByClauseSyntax>();
            Assert.Same(orderBy.O, orderBy.XsOrigin.Token(ob.OrderByKeyword));
            Assert.Equal(2, orderBy._Orders.Count);
            for (int i = 0; i < 2; i++)
            {
                var order = orderBy._Orders[i];
                Assert.Same(order, orderBy.XsOrigin.Context<XP.OrderingContext>(ob.Orderings[i]));
                var ordering = order.XsOrigin!.Red<OrderingSyntax>();
                Assert.Same(order.Expr, order.XsOrigin.Context<XP.ExpressionContext>(ordering.Expression));
                Assert.Same(order.Direction, order.XsOrigin.Token(ordering.AscendingOrDescendingKeyword));
            }
            Assert.NotNull(orderBy._Orders[0].Direction);
            Assert.Null(orderBy._Orders[1].Direction);

            var group = Assert.IsType<XP.GroupClauseContext>(query.Body.SorG);
            Assert.Same(group, bo.Context<XP.SelectOrGroupclauseContext>(body.SelectOrGroup));
            var g = group.XsOrigin!.Red<GroupClauseSyntax>();
            Assert.Same(group.G, group.XsOrigin.Token(g.GroupKeyword));
            Assert.Same(group.B, group.XsOrigin.Token(g.ByKeyword));
            Assert.Same(group.Expr, group.XsOrigin.Context<XP.ExpressionContext>(g.GroupExpression));
            Assert.Same(group.ByExpr, group.XsOrigin.Context<XP.ExpressionContext>(g.ByExpression));

            var into = query.Body.Continuation;
            Assert.Same(into, bo.Context<XP.QueryContinuationContext>(body.Continuation!));
            var c = into.XsOrigin!.Red<QueryContinuationSyntax>();
            Assert.Same(into.I, into.XsOrigin.Token(c.IntoKeyword));
            Assert.Same(into.Id, into.XsOrigin.Context<XP.IdentifierContext>(c.Identifier));
            Assert.Same(into.Body, into.XsOrigin.Context<XP.QueryBodyContext>(c.Body));
            var select = Assert.IsType<XP.SelectClauseContext>(into.Body.SorG);
            var s = select.XsOrigin!.Red<SelectClauseSyntax>();
            Assert.Same(select.S, select.XsOrigin.Token(s.SelectKeyword));
            Assert.Same(select.Expr, select.XsOrigin.Context<XP.ExpressionContext>(s.Expression));
        }

        [Fact]
        public void Names_OneRolePerRule()
        {
            var tree = Bridge("FUNCTION F() AS VOID\r\nLOCAL a AS Foo\r\nLOCAL b AS A.B<Foo>\r\nLOCAL c AS GLOBAL::X.Y\r\nLOCAL d AS Z::W\r\nRETURN\r\n");
            var types = All<XP.SimpleDatatypeContext>(tree).Where(t => t.Parent is XP.LocalvarContext).ToArray();
            Assert.Equal(4, types.Length);

            // one node, six rules
            var type = types[0].TypeName;
            Assert.Same(type, types[0].XsOrigin!.Own<XP.TypeNameContext>(XsRole.TypeName));
            var name = Assert.IsType<XP.SimpleOrAliasedNameContext>(type.Name);
            Assert.Same(name, type.XsOrigin!.Own<XP.NameContext>(XsRole.Name));
            var aliased = Assert.IsType<XP.IdentifierOrGenericNameContext>(name.Name);
            Assert.Same(aliased, name.XsOrigin!.Own<XP.AliasedNameContext>(XsRole.AliasedName));
            Assert.Same(aliased.Name, aliased.XsOrigin!.Own<XP.SimpleNameContext>(XsRole.SimpleName));
            var identifier = aliased.Name.XsOrigin!.Red<IdentifierNameSyntax>().Identifier;
            Assert.Same(aliased.Name.Id, aliased.Name.XsOrigin.Context<XP.IdentifierContext>(identifier, XsRole.Identifier));

            // A.B<Foo>
            var qualified = Assert.IsType<XP.QualifiedNameContext>(types[1].TypeName.Name);
            var q = qualified.XsOrigin!.Red<QualifiedNameSyntax>();
            Assert.Same(qualified.Left, qualified.XsOrigin.Context<XP.NameContext>(q.Left, XsRole.Name));
            Assert.Same(qualified.Right, qualified.XsOrigin.Context<XP.SimpleNameContext>(q.Right, XsRole.SimpleName));
            var generic = qualified.Right.XsOrigin!.Red<GenericNameSyntax>();
            Assert.Same(qualified.Right.GenericArgList, qualified.Right.XsOrigin.Context<XP.GenericArgumentListContext>(generic.TypeArgumentList));
            var args = qualified.Right.GenericArgList;
            Assert.Same(Assert.Single(args._GenericArgs), args.XsOrigin!.Context<XP.DatatypeContext>(args.XsOrigin.Red<TypeArgumentListSyntax>().Arguments[0]!));

            // GLOBAL::X.Y and Z::W
            var global = All<XP.GlobalQualifiedNameContext>(types[2]).Single();
            var g = global.XsOrigin!.Red<AliasQualifiedNameSyntax>();
            Assert.Same(global.Global, global.XsOrigin.Token(g.Alias));
            Assert.Same(global.Right, global.XsOrigin.Context<XP.SimpleNameContext>(g.Name, XsRole.SimpleName));
            var alias = All<XP.AliasQualifiedNameContext>(types[3]).Single();
            var z = alias.XsOrigin!.Red<AliasQualifiedNameSyntax>();
            Assert.Same(alias.Alias, alias.XsOrigin.Context<XP.IdentifierNameContext>(z.Alias, XsRole.Name));
            Assert.Same(alias.Alias.Id, alias.Alias.XsOrigin!.Own<XP.IdentifierContext>(XsRole.Identifier));
            Assert.Same(alias.Right, alias.XsOrigin.Context<XP.SimpleNameContext>(z.Name, XsRole.SimpleName));
        }

        [Theory]
        [InlineData("Foo<INT>", 1, 0)]
        [InlineData("Foo<INT, STRING>", 2, 0)]
        [InlineData("Foo< >", 0, 0)]
        [InlineData("Foo<,>", 0, 1)]
        [InlineData("Foo<,,>", 0, 2)]
        public void GenericArguments_Parts(string type, int types, int commas)
        {
            // an omitted argument of an unbound generic type has a node, but no context
            var tree = Bridge("FUNCTION F() AS VOID\r\n? TYPEOF(" + type + ")\r\nRETURN\r\n");
            var list = All<XP.GenericArgumentListContext>(tree).Single();
            var parts = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationCore.GenericArguments(list.XsOrigin!);
            Assert.Equal(types, parts.Types.Count);
            Assert.Equal(list._GenericArgs, parts.Types);
            Assert.Equal(commas, parts.Commas);
        }

        [Fact]
        public void DataTypes_Parts()
        {
            var tree = Bridge("FUNCTION F(p AS INT PTR) AS TUPLE(a AS INT, STRING)\r\nLOCAL b AS LONG[,][]\r\nLOCAL c AS INT?\r\nLOCAL d AS ARRAY OF Foo\r\n" +
                "? TYPEOF(X.Y[,])\r\nRETURN NULL\r\n");
            var pointer = All<XP.PtrDatatypeContext>(tree).Single();
            Assert.Same(pointer.TypeName, pointer.XsOrigin!.Context<XP.TypeNameContext>(pointer.XsOrigin.Red<PointerTypeSyntax>().ElementType, XsRole.TypeName));
            var keyword = pointer.TypeName.XsOrigin!.Red<PredefinedTypeSyntax>().Keyword;
            Assert.Null(pointer.TypeName.XsOrigin.OwnOpt<XP.NameContext>(XsRole.Name));
            Assert.Same(pointer.TypeName.NativeType, pointer.TypeName.XsOrigin.Context<XP.NativeTypeContext>(keyword));
            Assert.Same(pointer.TypeName.NativeType.Token, pointer.TypeName.NativeType.XsOrigin!.FirstToken);

            var nullable = All<XP.NullableDatatypeContext>(tree).Single();
            Assert.Same(nullable.TypeName, nullable.XsOrigin!.Context<XP.TypeNameContext>(nullable.XsOrigin.Red<NullableTypeSyntax>().ElementType, XsRole.TypeName));
            var arrayOf = All<XP.ArrayOfTypeContext>(tree).Single();
            Assert.Same(arrayOf.TypeName, arrayOf.XsOrigin!.Context<XP.TypeNameContext>(arrayOf.XsOrigin.Red<ArrayOfTypeSyntax>().ElementType, XsRole.TypeName));

            var tuple = All<XP.TupleDatatypeContext>(tree).Single();
            Assert.Same(tuple.TupleType, tuple.XsOrigin!.Own<XP.TupleTypeContext>(XsRole.Value));
            var elements = tuple.TupleType.XsOrigin!.Red<TupleTypeSyntax>().Elements;
            Assert.Equal(2, elements.Count);
            for (int i = 0; i < 2; i++)
            {
                var element = tuple.TupleType._Elements[i];
                Assert.Same(element, tuple.TupleType.XsOrigin.Context<XP.TupleTypeElementContext>(elements[i]!));
                var e = element.XsOrigin!.Red<TupleTypeElementSyntax>();
                Assert.Same(element.datatype(), element.XsOrigin.Context<XP.DatatypeContext>(e.Type));
                if (i == 0)
                {
                    Assert.Same(element.identifierName(), element.XsOrigin.Context<XP.IdentifierNameContext>(e.Identifier, XsRole.Name));
                }
                else
                {
                    Assert.Null(element.XsOrigin.Token(e.Identifier));
                }
            }

            // LONG[,][]: an array type; X.Y[,] inside TYPEOF: an element access without indices
            var arrays = All<XP.ArrayDatatypeContext>(tree).ToArray();
            Assert.Equal(2, arrays.Length);
            var array = arrays[0].XsOrigin!.Red<ArrayTypeSyntax>();
            Assert.Same(arrays[0].TypeName, arrays[0].XsOrigin!.Context<XP.TypeNameContext>(array.ElementType, XsRole.TypeName));
            Assert.Equal(2, arrays[0]._Ranks.Count);
            for (int i = 0; i < 2; i++)
            {
                Assert.Same(arrays[0]._Ranks[i], arrays[0].XsOrigin!.Context<XP.ArrayRankContext>(array.RankSpecifiers[i]));
            }
            var access = arrays[1].XsOrigin!.Red<ElementAccessExpressionSyntax>();
            Assert.Same(arrays[1].TypeName, arrays[1].XsOrigin!.Context<XP.TypeNameContext>(access.Expression, XsRole.TypeName));
            var rank = Assert.Single(arrays[1]._Ranks);
            Assert.Same(rank, arrays[1].XsOrigin!.Context<XP.ArrayRankContext>(access.OpenBracketToken));
            Assert.Equal(rank._Commas.Count, rank.XsOrigin!.Red<ElementAccessExpressionSyntax>().Arguments.SeparatorCount);
        }

        [Fact]
        public void AliasAndMacro_Parts()
        {
            var tree = Bridge("FUNCTION F(n, c, x) AS USUAL\r\nx := _FIELD->A1\r\nx := _FIELD->B1->B2\r\nx := C1->C2\r\nx := (n)->D1\r\n" +
                "x := E1->&c\r\nx := (n)->&c\r\nx := _FIELD->F1->&(c)\r\nx := _FIELD->&c\r\n" +
                "x := G1->(RecNo())\r\nx := (n + 1)->H1\r\nx := G1->(x)->I1\r\nx := &c + &(c + \"1\")\r\nRETURN x\r\n");
            foreach (var aliased in All<XP.AliasedExpressionContext>(tree))
            {
                // the aliasedExpression and the form inside it are built from one node
                Assert.Same(aliased.Expr, aliased.XsOrigin!.Own<XP.AliasExpressionContext>(XsRole.Value));
            }

            static NameExpressionSyntax Name(ExpressionSyntax node) => Assert.IsType<NameExpressionSyntax>(node);
            static void SameId(XP.IdentifierContext context, XsOrigin o, ExpressionSyntax node)
                => Assert.Same(context, o.Context<XP.IdentifierContext>(Name(node).Identifier, XsRole.Identifier));
            static void SameExpr(XP.ExpressionContext context, XsOrigin o, ExpressionSyntax node)
                => Assert.Same(context, o.Context<XP.ExpressionContext>(node));

            var fields = All<XP.AliasedFieldContext>(tree).ToArray();
            Assert.Equal(new[] { "A1", "B2", "C2", "D1", "I1" }, fields.Select(f => f.Field.GetText()));
            for (int i = 0; i < fields.Length; i++)
            {
                var o = fields[i].XsOrigin!;
                var b = o.Red<BinaryExpressionSyntax>();
                if (i == 1)
                {
                    // FIELD->B1->B2: the right side is B1->B2
                    var right = Assert.IsType<BinaryExpressionSyntax>(b.Right);
                    SameId(fields[i].Alias, o, right.Left);
                    SameId(fields[i].Field, o, right.Right);
                    continue;
                }
                SameId(fields[i].Field, o, b.Right);
                if (b.Left is ParenthesizedExpressionSyntax area)
                {
                    SameId(fields[i].Area, o, area.Expressions[0]!);
                }
                else if (i == 0)
                {
                    Assert.Null(fields[i].Alias);
                    Assert.Equal(XP.FIELD, o.Token(Name(b.Left).Identifier)!.Type);
                }
                else
                {
                    SameId(fields[i].Alias, o, b.Left);
                }
            }

            var late = All<XP.AliasedFieldLateContext>(tree).ToArray();
            Assert.Equal(4, late.Length);
            for (int i = 0; i < late.Length; i++)
            {
                var o = late[i].XsOrigin!;
                var b = o.Red<BinaryExpressionSyntax>();
                if (i == 2)
                {
                    b = Assert.IsType<BinaryExpressionSyntax>(b.Right);
                }
                SameExpr(late[i].Field, o, Assert.IsType<UnaryExpressionSyntax>(b.Right).Operand);
                if (i == 1)
                {
                    SameId(late[i].Area, o, Assert.IsType<ParenthesizedExpressionSyntax>(b.Left).Expressions[0]!);
                }
                else
                {
                    SameId(late[i].Alias, o, b.Left);
                }
            }

            var exprs = All<XP.AliasedExprContext>(tree).ToArray();
            Assert.Equal(3, exprs.Length);
            var call = exprs[0].XsOrigin!.Red<BinaryExpressionSyntax>();
            SameId(exprs[0].Id, exprs[0].XsOrigin!, call.Left);
            SameExpr(exprs[0].Expr, exprs[0].XsOrigin!, Assert.IsType<ParenthesizedExpressionSyntax>(call.Right).Expressions[0]!);
            var field = exprs[1].XsOrigin!.Red<BinaryExpressionSyntax>();
            SameExpr(exprs[1].Alias, exprs[1].XsOrigin!, Assert.IsType<ParenthesizedExpressionSyntax>(field.Left).Expressions[0]!);
            SameExpr(exprs[1].Expr, exprs[1].XsOrigin!, field.Right);
            // G1->(x)->I1: the parentheses belong to the right side
            SameExpr(exprs[2].Expr, exprs[2].XsOrigin!, exprs[2].XsOrigin!.Red<BinaryExpressionSyntax>().Right);

            var name = All<XP.MacroNameContext>(tree).Single();
            var operand = Name(name.XsOrigin!.Red<UnaryExpressionSyntax>().Operand);
            Assert.Same(name.Name, name.XsOrigin.Context<XP.IdentifierNameContext>(operand.Identifier, XsRole.Name));
            var macro = All<XP.MacroContext>(tree).Single();
            SameExpr(macro.Expr, macro.XsOrigin!, Assert.IsType<ParenthesizedExpressionSyntax>(macro.XsOrigin!.Red<UnaryExpressionSyntax>().Operand).Expressions[0]!);
        }

        [Fact]
        public void Antlr_NoOrigin()
        {
            var fe = FrontEnd.Run("FUNCTION F() AS VOID\r\nDO WHILE TRUE\r\nENDDO\r\n", "origin.prg", LexParity.OptionsFor("VO", null, noStdDef: false));
            Assert.Null(All<XP.WhileStmtContext>(fe.AntlrTree!).Single().XsOrigin);
        }

        [Fact]
        public void ArraysAnonymousTypesTuples_Parts()
        {
            // the primary and the rule inside it are both built from the node; an omitted array element has no expression
            var tree = Bridge("FUNCTION F(s AS STRING) AS VOID\r\n? <INT>{1, 2}, {1, , 3}, CLASS{N := 1, s:Length}, TUPLE{X := 1, s}\r\n");
            var arrays = All<XP.LiteralArrayExpressionContext>(tree).ToList();
            Assert.Equal(2, arrays.Count);
            foreach (var e in arrays)
            {
                var o = e.XsOrigin!;
                var la = o.Red<LiteralArrayExpressionSyntax>();
                Assert.Same(e.LiteralArray, o.Own<XP.LiteralArrayContext>(XsRole.Value));
                Assert.Same(o, e.LiteralArray.XsOrigin);
                Assert.Same(e.LiteralArray.Type, o.ContextOpt<XP.DatatypeContext>(la.ElementType));
                Assert.Equal(la.Elements.Count, e.LiteralArray._Elements.Count);
                for (int i = 0; i < la.Elements.Count; i++)
                {
                    var el = e.LiteralArray._Elements[i];
                    Assert.Same(el, o.Context<XP.ArrayElementContext>(la.Elements[i]));
                    var expr = el.XsOrigin!.Red<ArgumentSyntax>().Expression;
                    Assert.Same(el.Expr, el.XsOrigin.ContextOpt<XP.ExpressionContext>(expr is OmittedExpressionSyntax ? null : expr));
                }
            }
            Assert.NotNull(arrays[0].LiteralArray.Type);
            Assert.Null(arrays[1].LiteralArray.Type);
            Assert.Null(arrays[1].LiteralArray._Elements[1].Expr);

            var anon = All<XP.AnonTypeExpressionContext>(tree).Single();
            var ao = anon.XsOrigin!;
            Assert.Same(anon.AnonType, ao.Own<XP.AnonTypeContext>(XsRole.Value));
            Assert.Same(ao, anon.AnonType.XsOrigin);
            var members = ao.Red<AnonymousObjectCreationExpressionSyntax>().Members;
            Assert.Equal(2, anon.AnonType._Members.Count);
            for (int i = 0; i < members.Count; i++)
            {
                var m = anon.AnonType._Members[i];
                Assert.Same(m, ao.Context<XP.AnonMemberContext>(members[i]));
                var node = m.XsOrigin!.Red<AnonymousMemberSyntax>();
                Assert.Same(m.Name, m.XsOrigin.ContextOpt<XP.IdentifierNameContext>(node.Name));
                Assert.Same(m.Expr, m.XsOrigin.Context<XP.ExpressionContext>(node.Expression));
            }
            Assert.NotNull(anon.AnonType._Members[0].Name);
            Assert.Null(anon.AnonType._Members[1].Name);

            var tuple = All<XP.TupleExpressionContext>(tree).Single();
            var te = tuple.XsOrigin!;
            Assert.Same(tuple.TupleExpr, te.Own<XP.TupleExprContext>(XsRole.Value));
            Assert.Same(te, tuple.TupleExpr.XsOrigin);
            var args = te.Red<TupleExpressionSyntax>().Arguments;
            Assert.Equal(2, tuple.TupleExpr._Args.Count);
            for (int i = 0; i < args.Count; i++)
            {
                var a = tuple.TupleExpr._Args[i];
                Assert.Same(a, te.Context<XP.TupleExprArgumentContext>(args[i]));
                var node = a.XsOrigin!.Red<AnonymousMemberSyntax>();
                Assert.Same(a.Name, a.XsOrigin.ContextOpt<XP.IdentifierNameContext>(node.Name));
                Assert.Same(a.Expr, a.XsOrigin.Context<XP.ExpressionContext>(node.Expression));
            }
            Assert.NotNull(tuple.TupleExpr._Args[0].Name);
            Assert.Null(tuple.TupleExpr._Args[1].Name);
        }

        [Fact]
        public void CtorCallsAndInitializers_Parts()
        {
            // an initializervalue and an initializerMember are keyed with the Initializer role: the expression, the nested
            // initializer or the complexInitExpr in them is built from the same node
            var tree = Bridge("FUNCTION F(s AS STRING) AS VOID\r\n" +
                "? P{}{X := 1, L := {2}}, List<INT>{1}{2, s:Length}, Dictionary<STRING, INT>{}{{\"a\", 1}}, D{NULL, @G()}, INT[]{2}\r\n");
            var ctors = All<XP.CtorCallContext>(tree).ToList();
            Assert.Equal(4, ctors.Count);
            foreach (var c in ctors)
            {
                var o = c.XsOrigin!;
                var oc = o.Red<ObjectCreationExpressionSyntax>();
                Assert.Same(c.Type, o.Context<XP.DatatypeContext>(oc.Type));
                Assert.Same(c.ArgList, o.Own<XP.ArgumentListContext>(XsRole.CallArguments));
                Assert.Same(c.Init, o.ContextOpt<XP.ObjectOrCollectioninitializerContext>(oc.Initializer));
                if (c.Init != null)
                {
                    var inner = (XSharpParserRuleContext?)c.Init.ObjInit ?? c.Init.CollInit;
                    Assert.Same(inner, c.Init.XsOrigin!.Own<XSharpParserRuleContext>(XsRole.Value));
                }
            }
            Assert.Null(ctors[3].Init);

            var obj = ctors[0].Init.ObjInit;
            var members = obj.XsOrigin!.Red<ObjectInitializerExpressionSyntax>().Members;
            Assert.Equal(2, obj._Members.Count);
            for (int i = 0; i < members.Count; i++)
            {
                var mi = obj._Members[i];
                Assert.Same(mi, obj.XsOrigin.Context<XP.MemberinitializerContext>(members[i]));
                var node = mi.XsOrigin!.Red<MemberInitializerSyntax>();
                Assert.Same(mi.Name, mi.XsOrigin.Context<XP.IdentifierNameContext>(node.Name));
                Assert.Same(mi.Expr, mi.XsOrigin.Context<XP.InitializervalueContext>(node.Value, XsRole.Initializer));
                Assert.Same((XSharpParserRuleContext?)mi.Expr.Expr ?? mi.Expr.Init, mi.Expr.XsOrigin!.Own<XSharpParserRuleContext>(XsRole.Node));
            }
            Assert.NotNull(obj._Members[0].Expr.Expr);
            Assert.NotNull(obj._Members[1].Expr.Init.CollInit);

            foreach (var coll in new[] { ctors[1].Init.CollInit, ctors[2].Init.CollInit })
            {
                var elements = coll.XsOrigin!.Red<CollectionInitializerExpressionSyntax>().Elements;
                Assert.Equal(elements.Count, coll._Members.Count);
                for (int i = 0; i < elements.Count; i++)
                {
                    var im = coll._Members[i];
                    Assert.Same(im, coll.XsOrigin.Context<XP.InitializerMemberContext>(elements[i], XsRole.Initializer));
                    Assert.Same((XSharpParserRuleContext?)im.Expr ?? im.Init, im.XsOrigin!.Own<XSharpParserRuleContext>(XsRole.Node));
                }
            }
            var complex = ctors[2].Init.CollInit._Members[0].Init;
            var nested = complex.XsOrigin!.Red<CollectionInitializerExpressionSyntax>().Elements;
            Assert.Equal(2, complex._Members.Count);
            for (int i = 0; i < nested.Count; i++)
            {
                Assert.Same(complex._Members[i], complex.XsOrigin.Context<XP.InitializerMemberContext>(nested[i], XsRole.Initializer));
            }

            var dc = All<XP.DelegateCtorCallContext>(tree).Single();
            var dco = dc.XsOrigin!;
            var dnode = dco.Red<ObjectCreationExpressionSyntax>();
            var func = (InvocationExpressionSyntax)((UnaryExpressionSyntax)dnode.Arguments[1].Expression!).Operand;
            Assert.Same(dc.Type, dco.Context<XP.DatatypeContext>(dnode.Type));
            Assert.Same(dc.Obj, dco.Context<XP.ExpressionContext>(dnode.Arguments[0].Expression!));
            Assert.Same(dc.Func, dco.Context<XP.NameContext>(func.Expression));
        }
    }
}
