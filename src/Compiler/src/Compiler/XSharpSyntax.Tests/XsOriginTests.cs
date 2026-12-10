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
    /// control statements from: a child's context is found by its node and its first token, also where the new parser shares one
    /// green node between two occurrences.
    /// </summary>
    public class XsOriginTests
    {
        private static XSharpParserRuleContext Bridge(string source, string dialect = "VO")
        {
            var fe = FrontEnd.Run(source, "origin.prg", LexParity.OptionsFor(dialect, null, noStdDef: false));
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
        public void Antlr_NoOrigin()
        {
            var fe = FrontEnd.Run("FUNCTION F() AS VOID\r\nDO WHILE TRUE\r\nENDDO\r\n", "origin.prg", LexParity.OptionsFor("VO", null, noStdDef: false));
            Assert.Null(All<XP.WhileStmtContext>(fe.AntlrTree!).Single().XsOrigin);
        }
    }
}
