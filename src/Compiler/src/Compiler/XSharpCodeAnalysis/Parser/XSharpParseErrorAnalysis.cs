//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable
using System.Collections.Generic;
using System.Linq;
using Antlr4.Runtime;
using Antlr4.Runtime.Misc;
using Antlr4.Runtime.Tree;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XS = XSharp.Syntax;
using XsOrigin = XSharp.Syntax.Bridge.XsOrigin;
using XsRole = XSharp.Syntax.Bridge.XsRole;
using XsSignature = XSharp.Syntax.Bridge.XsSignature;

namespace Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax
{
    internal class XSharpParseErrorAnalysis : XSharpBaseListener
    {
        readonly XSharpParser _parser;
        readonly IList<ParseErrorData> _parseErrors;
        readonly CSharpParseOptions _options;
        readonly List<PragmaOption> _pragmas;

        public XSharpParseErrorAnalysis(XSharpParser parser, IList<ParseErrorData> parseErrors,
            CSharpParseOptions options, List<PragmaOption> pragmas)
        {
            _parser = parser;
            _parseErrors = parseErrors;
            _options = options;
            _pragmas = pragmas;
        }

        private void NotInDialect(XSharpParserRuleContext context, string msg)
        {
            _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_FeatureNotAvailableInDialect, msg, _options.Dialect.ToString()));
        }
        private void NotInCore(XSharpParserRuleContext context, string msg)
        {
            if (_options.Dialect == XSharpDialect.Core)
            {
                NotInDialect(context, msg);
            }
        }
        void CheckExpressionBodyStatements(XSharpParser.ExpressionContext body, XSharpParser.StatementBlockContext statements)
        {
            if (body != null && statements?._Stmts.Count > 0)
            {
                _parseErrors.Add(new ParseErrorData(body, ErrorCode.ERR_BlockBodyAndExpressionBody));
            }
        }
        /// <summary>The context of a statement block of a node lowered from the new tree (<see cref="XsOrigin"/>).</summary>
        private static XSharpParser.StatementBlockContext Block(XsOrigin o, XS.StatementBlockSyntax statements)
            => o.Context<XSharpParser.StatementBlockContext>(statements);

        void CheckEmptyBlock(XSharpParserRuleContext context, XSharpParser.StatementBlockContext statements, string blockType)
        {
            if (statements != null && statements._Stmts.Count == 0)
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.WRN_EmptyStatement, blockType));
            }
        }
        private void checkMissingKeyword(object endToken, ParserRuleContext context, string msg)
        {
            if (endToken == null)
            {
                // if there is an error inside the start .. end then there is no need to report
                // a missing end
                int start = context.Start.StartIndex;
                int end = context.Stop.StopIndex;
                bool haserrorinblock = false;
                foreach (var error in _parseErrors)
                {
                    if (!ErrorFacts.IsWarning(error.Code))
                    {
                        if (error.Node.Position > start && error.Node.Position < end)
                        {

                            haserrorinblock = true;
                            break;
                        }
                    }
                }
                if (!haserrorinblock)
                {
                    var err = ErrorCode.ERR_SyntaxError;
                    IToken anchor = context.Stop;
                    if (anchor == null)
                        anchor = context.Start;
                    var errdata = new ParseErrorData(anchor, err, msg);
                    _parseErrors.Add(errdata);
                }
            }
            return;
        }

        public override void VisitErrorNode([NotNull] IErrorNode node)
        {
            if (node.Symbol.Type == XSharpLexer.INCOMPLETE_STRING_CONST)
            {
                var err = ErrorCode.ERR_UnterminatedStringLit;
                IToken anchor = node.Symbol;
                var errdata = new ParseErrorData(anchor, err);
                _parseErrors.Add(errdata);
            }
            else if (node.Symbol.Type == XSharpLexer.INVALID_NUMBER)
            {
                var err = ErrorCode.ERR_InvalidNumber;
                IToken anchor = node.Symbol;
                var errdata = new ParseErrorData(anchor, err);
                _parseErrors.Add(errdata);
            }
            //else
            //{
            //    _parseErrors.Add(new ParseErrorData(node, ErrorCode.ERR_SyntaxError, node));
            //}
        }

        // Check for incorrect operators
        public override void ExitAssignoperator([NotNull] XSharpParser.AssignoperatorContext context)
        {
            if (context.Op.Type != XSharpParser.ASSIGN_OP && !_options.HasOption(CompilerOption.AllowOldStyleAssignments, context, _pragmas))
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_AssignmentOperatorExpected));
            }
        }
        public override void ExitWhileStmt([NotNull] XSharpParser.WhileStmtContext context)
        {
            var o = context.XsOrigin;
            var block = o != null ? Block(o, o.Red<XS.DoWhileStatementSyntax>().Statements) : context.StmtBlk;
            CheckEmptyBlock(context, block, "[DO] WHILE statement");
        }
        public override void ExitWithBlock([NotNull] XSharpParser.WithBlockContext context)
        {
            var o = context.XsOrigin;
            var block = o != null ? Block(o, o.Red<XS.WithStatementSyntax>().Block) : context.StmtBlk;
            CheckEmptyBlock(context, block, "WITH block");
        }
        public override void ExitRepeatStmt([NotNull] XSharpParser.RepeatStmtContext context)
        {
            var o = context.XsOrigin;
            var block = o != null ? Block(o, o.Red<XS.RepeatStatementSyntax>().Block) : context.StmtBlk;
            CheckEmptyBlock(context, block, "REPEAT statement");
        }

        public override void ExitCallingconvention([NotNull] XSharpParser.CallingconventionContext context)
        {
            if (_options.Dialect == XSharpDialect.Core)
            {
                // the origin is the declaration node
                var convention = context.XsOrigin is { } o ? o.Token(XsSignature.Of(o.Red<Microsoft.CodeAnalysis.SyntaxNode>()).CallingConvention) : context.Convention;
                if (convention.Type == XSharpParser.CLIPPER)
                {
                    NotInDialect(context, "Clipper calling convention");
                }
            }
        }
        public override void ExitForeachStmt([NotNull] XSharpParser.ForeachStmtContext context)
        {
            var o = context.XsOrigin;
            var block = o != null ? Block(o, o.Red<XS.ForeachStatementSyntax>().Statements) : context.StmtBlk;
            CheckEmptyBlock(context, block, "FOREACH statement");
        }

        public override void ExitDoStmt([NotNull] XSharpParser.DoStmtContext context)
        {
            var o = context.XsOrigin;
            var amp = o != null ? o.Token(o.Red<XS.DoStatementSyntax>().AmpToken) : context.Amp;
            if (amp != null)
            {
                NotInCore(context, "DO Statement with procedure name inside variable");
            }
        }

        public override void ExitLocalfuncproc([NotNull] XSharpParser.LocalfuncprocContext context)
        {
            if (context.XsOrigin is { } o)
            {
                var lf = o.Red<XS.LocalFunctionStatementSyntax>();
                var keyword = o.Token(lf.Keyword);
                ValidateFuncProcEnd(keyword, EndToken(o, lf.End), EndTrailingToken(o, lf.End));
                var s = XsSignature.Of(lf);
                bool hasType = o.Token(s.AsKeyword) != null;
                if (keyword.Type == XSharpParser.PROCEDURE)
                {
                    var typeStart = hasType ? o.Token(s.ReturnType!.GetFirstToken()) : null;
                    if (typeStart != null && typeStart.Type != XSharpLexer.VOID)
                    {
                        _parseErrors.Add(new ParseErrorData(typeStart, ErrorCode.ERR_UnexpectedToken, TokenText(o, s.ReturnType!)));
                    }
                }
                else if (!hasType)
                {
                    // local function should have type
                    _parseErrors.Add(new ParseErrorData(o.Token(s.LastToken), ErrorCode.ERR_TypeExpected));
                }
                if (s.Parameters != null)
                {
                    foreach (var p in s.Parameters.Parameters)
                    {
                        // parameters for local functions should have type
                        if (o.Token(p.AsKeyword) == null)
                        {
                            _parseErrors.Add(new ParseErrorData(o.Token(p.GetLastToken()), ErrorCode.ERR_TypeExpected));
                        }
                    }
                }
                return;
            }
            ValidateFuncProcEnd(context.T.Token, context.T1, context.T2?.Token);
            if (context.T.Token.Type == XSharpParser.PROCEDURE)
            {
                if (context.Sig.Type != null && context.Sig.Type.Start.Type != XSharpLexer.VOID)
                {
                    _parseErrors.Add(new ParseErrorData(context.Sig.Type.Start, ErrorCode.ERR_UnexpectedToken, context.Sig.Type.GetText()));
                }
            }
            else
            {
                // local function should have type
                if (context.Sig.Type == null)
                {
                    _parseErrors.Add(new ParseErrorData(context.Sig.Stop, ErrorCode.ERR_TypeExpected));
                }
            }
            if (context.Sig.ParamList != null)
            {
                foreach (var param in context.Sig.ParamList._Params)
                {
                    // parameters for local functions should have type
                    if (param.Type == null)
                    {
                        _parseErrors.Add(new ParseErrorData(param.Stop, ErrorCode.ERR_TypeExpected));

                    }
                    //if (param.Attributes != null)
                    //{
                    //    _parseErrors.Add(new ParseErrorData(param.Stop, ErrorCode.ERR_AttributesInLocalFuncDecl));
                    //}
                }
            }
        }

        public override void ExitSignature([NotNull] XSharpParser.SignatureContext context)
        {
            if (context.XsOrigin is { } o)
            {
                // the origin is the declaration node
                var s = XsSignature.Of(o.Red<Microsoft.CodeAnalysis.SyntaxNode>());
                if (s.ExpressionBody != null)
                {
                    var body = o.Context<XSharpParser.ExpressionContext>(s.ExpressionBody.Expression);
                    CheckExpressionBodyStatements(body, Block(o, s.Body));
                    // Clipper calling convention is not supported
                    if (s.Parameters != null && s.Parameters.Parameters.Any(p => o.Token(p.AsKeyword) == null))
                    {
                        _parseErrors.Add(new ParseErrorData(body, ErrorCode.ERR_ExpressionBodyClipperCallingConvention));
                    }
                }
                return;
            }
            if (context.ExpressionBody != null)
            {
                var parent = context.Parent as XSharpParser.IMemberWithBodyContext;
                if (parent != null && parent.Statements != null)
                {
                    CheckExpressionBodyStatements(context.ExpressionBody, parent.Statements);
                }
                // Clipper calling convention is not supported
                if (context.ParamList?._Params?.Count > 0)
                {
                    bool hasClipper = false;
                    foreach (XSharpParser.ParameterContext param in context.ParamList._Params)
                    {
                        if (param.Type == null)
                        {
                            hasClipper = true;
                            break;
                        }
                    }
                    if (hasClipper)
                    {
                        _parseErrors.Add(new ParseErrorData(context.ExpressionBody, ErrorCode.ERR_ExpressionBodyClipperCallingConvention));
                    }
                }
            }
        }

        private void ValidateFuncProcEnd(IToken T, IToken T1, IToken T2)
        {
            if (T2 != null && T2.Type != T.Type)
            {
                _parseErrors.Add(new ParseErrorData(T2, ErrorCode.ERR_UnExpectedExpected, T2.Text, T.Text));
            }
            var ok = true;
            string expected = "";
            if (T.Type == XSharpParser.PROCEDURE && T1 != null && T1.Type != XSharpParser.ENDPROC)
            {
                ok = false;
                expected = "ENDPROC or END PROCEDURE";
            }
            else if (T.Type == XSharpParser.FUNCTION && T1 != null && T1.Type != XSharpParser.ENDFUNC)
            {
                ok = false;
                expected = "ENDFUNC or END FUNCTION";
            }
            if (!ok)
            {
                _parseErrors.Add(new ParseErrorData(T2, ErrorCode.ERR_UnExpectedExpected, T1.Text, expected));
            }
        }

        public override void ExitFuncproc([NotNull] XSharpParser.FuncprocContext context)
        {
            if (context.XsOrigin is { } o)
            {
                var f = o.Red<XS.FunctionDeclarationSyntax>();
                var keyword = o.Token(f.Keyword);
                // VO style after the signature, else XPP style before FUNCTION / PROCEDURE
                var initExit = o.Token(f.InitExitClause) ?? o.Token(f.InitExitPrefix);
                if (initExit != null)
                {
                    CheckInitExit(context, initExit, keyword, f.ParameterList?.Parameters.Count ?? 0);
                }
                ValidateFuncProcEnd(keyword, EndToken(o, f.End), EndTrailingToken(o, f.End));
                return;
            }
            if (context.InitExit != null)
            {
                CheckInitExit(context, context.InitExit, context.T.Token, context.Sig.ParamList?._Params.Count ?? 0);
            }
            ValidateFuncProcEnd(context.T.Token, context.T1, context.T2?.Token);
        }

        /// <summary>The ENDFUNC / ENDPROC of an end clause (T1), null for END FUNCTION / END PROCEDURE and without end clause.</summary>
        private static IToken EndToken(XsOrigin o, XS.EndClauseSyntax end)
            => end != null && o.Token(end.TrailingToken) == null ? o.Token(end.EndKeyword) : null;

        /// <summary>The FUNCTION / PROCEDURE after END of an end clause (T2), null otherwise.</summary>
        private static IToken EndTrailingToken(XsOrigin o, XS.EndClauseSyntax end)
            => end != null ? o.Token(end.TrailingToken) : null;

        /// <summary>The text of a node as ANTLR's <c>GetText()</c> gives it: its tokens without trivia.</summary>
        private static string TokenText(XsOrigin o, Microsoft.CodeAnalysis.SyntaxNode node)
            => string.Concat(node.DescendantTokens().Select(t => o.Token(t)?.Text));

        private void CheckInitExit(XSharpParser.FuncprocContext context, IToken initExit, IToken keyword, int parameterCount)
        {
            if (!_options.HasRuntime)
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_FeatureNotAvailableInDialect, "Init/Exit procedure", _options.Dialect.ToString()));
            }

            if (keyword.Type != XSharpParser.PROCEDURE)
            {
                _parseErrors.Add(new ParseErrorData(initExit, ErrorCode.ERR_FunctionsCannotHaveInitExit));
            }
            else if (parameterCount > 0)
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_InitProceduresCannotDefineParameters));
            }
        }

        public override void ExitLocalvar([NotNull] XSharpParser.LocalvarContext context)
        {
            bool isDim = context.Dim != null;
            bool hasArraySub = context.ArraySub != null;
            if (isDim && !hasArraySub)
            {
                _parseErrors.Add(new ParseErrorData(context.DIM(), ErrorCode.ERR_ArrayInitializerExpected));
            }
            if (!isDim && hasArraySub && _options.Dialect == XSharpDialect.Core)
            {
                _parseErrors.Add(new ParseErrorData(context.ArraySub, ErrorCode.ERR_FeatureNotAvailableInDialect, "Indexed Local", _options.Dialect.ToString()));
            }
        }

        public override void ExitFoxdimvar([NotNull] XSharpParser.FoxdimvarContext context)
        {
            // only comes here in the Fox dialect
            if (XSharpTreeTransformationRT.FoxdimvarParts(context).Dims.Count > 2)
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_FoxDimensionDeclaration));
            }
        }

        public override void ExitForStmt([NotNull] XSharpParser.ForStmtContext context)
        {
            IToken Op = null;
            XSharpParser.StatementBlockContext block;
            var o = context.XsOrigin;
            if (o != null)
            {
                // the plain form's assignment operator; the declaration forms have none in ANTLR's tree (ForStmtContext.Op)
                var f = o.Red<XS.ForStatementSyntax>();
                if (f.LocalKeyword.Node == null && f.VarKeyword.Node == null)
                {
                    Op = o.Token(f.AssignToken);
                }
                block = Block(o, f.Statements);
            }
            else
            {
                if (context.AssignExpr is XSharpParser.BinaryExpressionContext)
                {
                    var bin = context.AssignExpr as XSharpParser.BinaryExpressionContext;
                    Op = bin.Op;
                }
                else if (context.AssignExpr is XSharpParser.AssignmentExpressionContext)
                {
                    var ass = context.AssignExpr as XSharpParser.AssignmentExpressionContext;
                    Op = ass.Op;
                }
                block = context.StmtBlk;
            }
            if (Op != null && Op.Type != XSharpParser.ASSIGN_OP && !_options.HasOption(CompilerOption.AllowOldStyleAssignments, context, _pragmas))
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_AssignmentOperatorExpected));
            }
            CheckEmptyBlock(context, block, "FOR statement");
        }
        public override void ExitIfStmt([NotNull] XSharpParser.IfStmtContext context)
        {
            // empty IF and ELSEIF are handled in the condblock
            var o = context.XsOrigin;
            var elseClause = o?.Red<XS.IfStatementSyntax>().ElseClause;
            var elseBlock = o == null ? context.ElseStmtBlk : elseClause != null ? Block(o, elseClause.Statements) : null;
            CheckEmptyBlock(elseBlock, elseBlock, "ELSE block");
        }
        public override void ExitCaseStmt([NotNull] XSharpParser.CaseStmtContext context)
        {
            // empty CASE blocks are handled in the Exitcondblock method
            var o = context.XsOrigin;
            int caseCount;
            XSharpParser.StatementBlockContext otherwiseBlock;
            if (o != null)
            {
                var dc = o.Red<XS.DoCaseStatementSyntax>();
                caseCount = dc.CaseClauses.Count;
                otherwiseBlock = dc.OtherwiseClause != null ? Block(o, dc.OtherwiseClause.Statements) : null;
            }
            else
            {
                caseCount = context._CaseBlocks.Count;
                otherwiseBlock = context.OtherwiseStmtBlk;
            }
            if (caseCount == 0 && otherwiseBlock == null)
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.WRN_EmptyStatement, "DO CASE statement"));
            }
            CheckEmptyBlock(otherwiseBlock, otherwiseBlock, "OTHERWISE block");
        }
        public override void ExitCondBlock([NotNull] XSharpParser.CondBlockContext context)
        {
            IToken st, then;
            XSharpParser.StatementBlockContext block;
            var o = context.XsOrigin;
            if (o != null)
            {
                // the block's node: the ELSEIF or CASE clause, for the first IF block the IF statement; a CASE has no THEN
                switch (o.Red<XS.XsSyntaxNode>())
                {
                    case XS.IfStatementSyntax i:
                        st = o.Token(i.IfKeyword);
                        then = o.Token(i.ThenKeyword);
                        block = Block(o, i.Statements);
                        break;
                    case XS.ElseIfClauseSyntax e:
                        st = o.Token(e.ElseIfKeyword);
                        then = o.Token(e.ThenKeyword);
                        block = Block(o, e.Statements);
                        break;
                    default:
                        var c = (XS.CaseClauseSyntax)o.Red<XS.XsSyntaxNode>();
                        st = o.Token(c.CaseKeyword);
                        then = null;
                        block = Block(o, c.Statements);
                        break;
                }
            }
            else
            {
                st = context.st;
                then = context.Then;
                block = context.StmtBlk;
            }
            if (then != null && st != null && st.Type == XSharpLexer.CASE)
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_UnexpectedToken, then));
            }
            CheckEmptyBlock(context, block, st.Text + " block");
        }
        public override void ExitTryStmt([NotNull] XSharpParser.TryStmtContext context)
        {
            var o = context.XsOrigin;
            int catches;
            XSharpParser.StatementBlockContext block, finBlock;
            if (o != null)
            {
                var tr = o.Red<XS.TryStatementSyntax>();
                catches = tr.Catches.Count;
                block = Block(o, tr.Block);
                finBlock = tr.Finally == null ? null : Block(o, tr.Finally.Block);
            }
            else
            {
                catches = context._CatchBlock.Count;
                block = context.StmtBlk;
                finBlock = context.FinBlock;
            }
            if (catches == 0 && finBlock == null)
            {
                var errdata = new ParseErrorData(context, ErrorCode.WRN_TryWithoutCatch);
                _parseErrors.Add(errdata);
            }
            CheckEmptyBlock(context, block, "TRY block");

            if (finBlock != null)
            {
                CheckEmptyBlock(finBlock, finBlock, "FINALLY block");
            }
        }
        public override void ExitCatchBlock([NotNull] XSharpParser.CatchBlockContext context)
        {
            var o = context.XsOrigin;
            var block = o != null ? Block(o, o.Red<XS.CatchClauseSyntax>().Block) : context.StmtBlk;
            CheckEmptyBlock(context, block, "CATCH block");
        }
        public override void ExitSwitchStmt([NotNull] XSharpParser.SwitchStmtContext context)
        {
            var o = context.XsOrigin;
            if ((o != null ? o.Red<XS.SwitchStatementSyntax>().Sections.Count : context._SwitchBlock.Count) == 0)
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.WRN_EmptyStatement, "SWITCH statement"));
            }
        }
        public override void ExitSwitchBlock([NotNull] XSharpParser.SwitchBlockContext context)
        {
            // Note that switch blocks MAY be empty!
        }
        public override void ExitSeqStmt([NotNull] XSharpParser.SeqStmtContext context)
        {
            NotInCore(context, "BEGIN SEQUENCE statement");
            var o = context.XsOrigin;
            XSharpParser.StatementBlockContext block, finBlock;
            if (o != null)
            {
                var sq = o.Red<XS.SequenceStatementSyntax>();
                block = Block(o, sq.Block);
                finBlock = sq.Finally == null ? null : Block(o, sq.Finally.Block);
            }
            else
            {
                block = context.StmtBlk;
                finBlock = context.FinBlock;
            }
            CheckEmptyBlock(context, block, "BEGIN SEQUENCE statement");
            if (finBlock != null)
            {
                CheckEmptyBlock(finBlock, finBlock, "FINALLY block");
            }
        }

        public override void ExitBlockStmt([NotNull] XSharpParser.BlockStmtContext context)
        {
            var o = context.XsOrigin;
            if (o != null)
            {
                var bs = o.Red<XS.BlockStatementSyntax>();
                var key = o.Token(bs.Keyword);
                var trailing = o.Token(bs.End.TrailingToken);
                // the trailing token is a blockTokens rule after SCOPE, CHECKED, UNCHECKED and UNSAFE only
                if (trailing != null && key.Type is XSharpLexer.SCOPE or XSharpLexer.CHECKED or XSharpLexer.UNCHECKED or XSharpLexer.UNSAFE
                    && key.Type != trailing.Type)
                {
                    _parseErrors.Add(new ParseErrorData(o.Context<XSharpParser.BlockTokensContext>(bs.End.TrailingToken), ErrorCode.ERR_UnexpectedToken,
                        trailing.Text));
                }
                CheckEmptyBlock(context, Block(o, bs.Block), key.Text + " block");
                return;
            }
            if (context.Key2 != null)
            {
                if (context.Key1.Token.Type != context.Key2.Token.Type)
                {
                    _parseErrors.Add(new ParseErrorData(context.Key2, ErrorCode.ERR_UnexpectedToken, context.Key2.Token.Text));
                }
            }
            // some rules have the token in the Key. Others in Key1.
            var token = context.Key;
            if (context.Key1 != null)
            {
                token = context.Key1.Token;
            }
            CheckEmptyBlock(context, context.StmtBlk, token.Text + " block");
        }

        public override void ExitBinaryExpression([NotNull] XSharpParser.BinaryExpressionContext context)
        {
            var (left, op, _, right) = context.XsOrigin != null ? XSharpTreeTransformationCore.BinaryParts(context.XsOrigin)
                : (context.Left, context.Op, context.Gt, context.Right);
            if (left != null && right == null && op.Type != XSharpLexer.DOTDOT)
            {
                var err = ErrorCode.ERR_SyntaxError;
                IToken anchor = context.Stop;
                if (anchor == null)
                    anchor = context.Start;
                var errdata = new ParseErrorData(anchor, err, "Expression after '" + op.Text + "' operator");
                _parseErrors.Add(errdata);
            }
        }

        private static bool IsFoxCastType(string name) => name.ToUpperInvariant() is
            "W" or "BLOB" or "C" or "CHAR" or "CHARACTER" or "Y" or "CURRENCY" or
            "D" or "DATE" or "T" or "DATETIME" or "B" or "DOUBLE" or "F" or "FLOAT" or
            "G" or "GENERAL" or "I" or "INT" or "INTEGER" or "L" or "LOGICAL" or
            "M" or "MEMO" or "N" or "NUM" or "NUMERIC" or "Q" or "VARBINARY" or
            "V" or "VARCHAR";

        public override void ExitFoxCastExpression([NotNull] XSharpParser.FoxCastExpressionContext context)
        {
            var type = context.XsOrigin != null ? XSharpTreeTransformationFox.FoxCastType(context.XsOrigin) : context.Type;
            if (type is { TokenIndex: >= 0 } && !IsFoxCastType(type.Text))
            {
                _parseErrors.Add(new ParseErrorData(type, ErrorCode.ERR_UnExpectedExpected, type.Text, "CAST type"));
            }
        }

        public override void ExitLiteralValue([NotNull] XSharpParser.LiteralValueContext context)
        {
            var token = context.XsOrigin != null ? XSharpTreeTransformationCore.LiteralToken(context.XsOrigin) : context.Token;
            if (token.Type == XSharpLexer.INCOMPLETE_STRING_CONST)
            {
                var err = ErrorCode.ERR_UnterminatedStringLit;
                IToken anchor = context.Stop;
                if (anchor == null)
                    anchor = context.Start;
                var errdata = new ParseErrorData(anchor, err);
                _parseErrors.Add(errdata);
            }
            else if (token.Type == XSharpLexer.INVALID_NUMBER)
            {
                var err = ErrorCode.ERR_InvalidNumber;
                IToken anchor = context.Stop;
                if (anchor == null)
                    anchor = context.Start;
                var errdata = new ParseErrorData(anchor, err);
                _parseErrors.Add(errdata);
            }
            else if (token.Type == XSharpLexer.NIL && _options.Dialect == XSharpDialect.Core)
            {
                NotInDialect(context, "NIL literal");
            }
        }
        public override void ExitFoxtextoutStmt(XSharpParser.FoxtextoutStmtContext context)
        {
            if (_options.Dialect != XSharpDialect.FoxPro)
            {
                NotInDialect(context, "TextMerge output statement ('\\' or '\\\\')");
            }
        }

        public override void ExitFoxdll(XSharpParser.FoxdllContext context)
        {
            if (_options.Dialect != XSharpDialect.FoxPro)
            {
                NotInDialect(context, "DECLARE - DLL statement");
            }
            if (XSharpTreeTransformationRT.FoxdllParts(context).Attributes != null)
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.WRN_Unsupported, "Adding Attributes to a DECLARE - DLL declaration"));
            }
        }

        public override void ExitTupleExpr([NotNull] XSharpParser.TupleExprContext context)
        {
            var o = context.XsOrigin;
            var (keyword, count) = o != null
                ? (o.Token(o.Red<XS.TupleExpressionSyntax>().TupleKeyword), o.Red<XS.TupleExpressionSyntax>().Arguments.Count)
                : (context.T, context._Args.Count);
            if (keyword != null && count < 2)
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_TupleTooFewElements));
            }
        }
        public override void ExitTupleType([NotNull] XSharpParser.TupleTypeContext context)
        {
            var tuple = context.XsOrigin?.Red<XS.TupleTypeSyntax>();
            var (keyword, elements) = tuple != null
                ? (context.XsOrigin.Token(tuple.TupleKeyword), tuple.Elements.Count)
                : (context.T, context._Elements.Count);
            if (keyword != null && elements < 2)
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_TupleTooFewElements));
            }
        }
        public override void ExitDesignationTypeExpr([NotNull] XSharpParser.DesignationTypeExprContext context)
        {
            var o = context.XsOrigin;
            if ((o != null ? o.Red<XS.DeclarationExpressionSyntax>().Variables.Count : context._Locals.Count) < 2)
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_TupleTooFewElements));
            }
        }
        public override void ExitDesignationExpr([NotNull] XSharpParser.DesignationExprContext context)
        {
            var o = context.XsOrigin;
            if ((o != null ? o.Red<XS.DeclarationExpressionSyntax>().Variables.Count : context._Ids.Count) < 2)
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_TupleTooFewElements));
            }
        }
        public override void ExitFielddecl(XSharpParser.FielddeclContext context)
        {
            NotInCore(context, "FIELD statement");
        }
        public override void EnterFoxfield([NotNull] XSharpParser.FoxfieldContext context)
        {
            string name = XSharpTreeTransformationRT.FoxfieldinitializerParts(XSharpTreeTransformationRT.FoxfieldParts(context).Initializer).Name.GetText();
            if (name.EndsWith("_COMATTRIB", System.StringComparison.OrdinalIgnoreCase))
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.WRN_FoxUnsupportedClause, "PEMName_COMATTRIB"));
            }
        }

        public override void ExitXFunctionExpression([NotNull] XSharpParser.XFunctionExpressionContext context)
        {
            NotInCore(context, context.XFunc.GetText().ToUpperInvariant() + " function");
        }

        public override void ExitFoxclsctor([NotNull] XSharpParser.FoxclsctorContext context)
        {
            _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_FoxCtorDtor));
        }
        public override void ExitFoxclsdtor([NotNull] XSharpParser.FoxclsdtorContext context)
        {
            _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_FoxCtorDtor));
        }

        public override void ExitFoxclass([NotNull] XSharpParser.FoxclassContext context)
        {
            var parts = XSharpTreeTransformationRT.FoxclassParts(context);
            if (parts.BaseType == null)
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_FoxAsClauseMandatory));
            }
            if (parts.OlePublic != null)
            {
                _parseErrors.Add(new ParseErrorData(parts.OlePublic, ErrorCode.WRN_FoxUnsupportedClause, "OLEPUBLIC"));
            }
        }

        public override void ExitFoxaddobjectclause([NotNull] XSharpParser.FoxaddobjectclauseContext context)
        {
            var parts = XSharpTreeTransformationRT.FoxaddobjectclauseParts(context);
            if (parts.NoInit != null)
            {
                _parseErrors.Add(new ParseErrorData(parts.NoInit, ErrorCode.WRN_FoxUnsupportedClause, parts.NoInit.Text));
            }
            if (parts.W != null)
            {
                _parseErrors.Add(new ParseErrorData(parts.W, ErrorCode.WRN_FoxUnsupportedClause, parts.W.Text));
            }
        }

        public override void ExitFoxpemcomattrib([NotNull] XSharpParser.FoxpemcomattribContext context)
        {
            _parseErrors.Add(new ParseErrorData(context, ErrorCode.WRN_FoxUnsupportedClause, "PEMName_COMATTRIB"));
        }
        public override void ExitFoximplementsclause([NotNull] XSharpParser.FoximplementsclauseContext context)
        {
            var (_, excl, library) = XSharpTreeTransformationRT.FoximplementsclauseParts(context);
            if (excl != null)
            {
                _parseErrors.Add(new ParseErrorData(excl, ErrorCode.WRN_FoxUnsupportedClause, "EXCLUDED"));
            }
            if (library != null)
            {
                _parseErrors.Add(new ParseErrorData(library, ErrorCode.WRN_FoxUnsupportedClause, "IN <classlibrary>"));
            }
        }

        public override void ExitConstructor([NotNull] XSharpParser.ConstructorContext context)
        {
            if (context.XsOrigin is { } o)
            {
                var c = o.Red<XS.ConstructorDeclarationSyntax>();
                CheckConstructor(context, c.Modifiers.Count > 0 ? ModifierTokens(o, c.Modifiers) : null, Block(o, c.Body), o.Token(c.ConstructorKeyword),
                    c.ExpressionBody != null ? o.Context<XSharpParser.ExpressionContext>(c.ExpressionBody.Expression) : null);
                return;
            }
            CheckConstructor(context, context.Modifiers?._Tokens, context.StmtBlk, context.c1, context.ExpressionBody);
        }

        private void CheckConstructor(XSharpParser.ConstructorContext context, IList<IToken> modifiers, XSharpParser.StatementBlockContext stmtBlk,
            IToken keyword, XSharpParser.ExpressionContext expressionBody)
        {
            if (HasToken(modifiers, XSharpParser.EXTERN))
            {
                if (stmtBlk._Stmts?.Count > 0)
                {
                    _parseErrors.Add(new ParseErrorData(stmtBlk, ErrorCode.ERR_ExternHasBody, "Constructor"));
                }
            }
            // only with modifiers, none of them STATIC
            if (context.isInInterface() && modifiers != null && !HasToken(modifiers, XSharpParser.STATIC))
            {
                _parseErrors.Add(new ParseErrorData(keyword, ErrorCode.ERR_InterfacesCantContainConstructors));
            }
            CheckExpressionBodyStatements(expressionBody, stmtBlk);
        }
        public override void ExitOperator_([NotNull] XSharpParser.Operator_Context context)
        {
            if (context.XsOrigin is { } o)
            {
                var op = o.Red<XS.OperatorDeclarationSyntax>();
                CheckOperator(op.Modifiers.Count > 0 ? ModifierTokens(o, op.Modifiers) : null, Block(o, op.Body),
                    op.ExpressionBody != null ? o.Context<XSharpParser.ExpressionContext>(op.ExpressionBody.Expression) : null);
                return;
            }
            CheckOperator(context.Modifiers?._Tokens, context.StmtBlk, context.ExpressionBody);
        }

        private void CheckOperator(IList<IToken> modifiers, XSharpParser.StatementBlockContext stmtBlk, XSharpParser.ExpressionContext expressionBody)
        {
            if (HasToken(modifiers, XSharpParser.EXTERN))
            {
                if (stmtBlk?._Stmts?.Count > 0)
                {
                    _parseErrors.Add(new ParseErrorData(stmtBlk, ErrorCode.ERR_ExternHasBody, "Operator"));
                }
            }
            CheckExpressionBodyStatements(expressionBody, stmtBlk);
        }
        public override void ExitClsvars([NotNull] XSharpParser.ClsvarsContext context)
        {
            if (context.isInInterface())
            {
                _parseErrors.Add(new ParseErrorData(context.Member, ErrorCode.ERR_InterfacesCantContainFields));
            }
        }

        private void interfacesCannotHaveTypes([NotNull] XSharpParser.ClassmemberContext context)
        {
            //if (context.isInInterface())
            //{
            //    _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_InterfacesCannotContainTypes));
            //}
        }

        public override void ExitVodllmethod([NotNull] XSharpParser.VodllmethodContext context)
        {
            _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_DLLMethodNotSupported));
        }

        public override void ExitVodll([NotNull] XSharpParser.VodllContext context)
        {
            var parts = context.XsOrigin != null ? XSharpTreeTransformationCore.VodllParts(context.XsOrigin) : XSharpTreeTransformationCore.DllParts.Of(context);
            if (parts.Attributes != null)
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.WRN_Unsupported, "Adding Attributes to a _DLL declaration"));
            }

            if (parts.Ordinal != null)
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_InvalidDLLEntryPoint,
                    "A numeric entrypoint (" + parts.Ordinal.Text.Substring(1) + ") is not supported in .Net"));
            }
            if (parts.Address != null || parts.Number != null)
            {
                if (parts.Address == null || parts.Number == null)
                {
                    _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_InvalidDLLEntryPoint, "Both the @ sign and the number must be specified"));
                }
                else if (parts.Address.StartIndex > parts.Entrypoint.StopIndex + 1
                    || parts.Number.StartIndex > parts.Address.StopIndex + 1)
                {
                    _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_InvalidDLLEntryPoint, "No spaces allowed in entrypoint name"));
                }
            }
            if (parts.CharSet != null)
            {
                var text = parts.CharSet.Text.ToUpperInvariant();
                if (text != "AUTO" && text != "ANSI" && text != "UNICODE")
                {
                    _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_UnExpectedExpected, parts.CharSet.Text, "AUTO', 'ANSI' or 'UNICODE"));
                }
            }
        }
        public override void ExitNestedClass([NotNull] XSharpParser.NestedClassContext context)
        {
            interfacesCannotHaveTypes(context);
        }
        public override void ExitNestedDelegate([NotNull] XSharpParser.NestedDelegateContext context)
        {
            interfacesCannotHaveTypes(context);
        }

        public override void ExitNestedEnum([NotNull] XSharpParser.NestedEnumContext context)
        {
            interfacesCannotHaveTypes(context);
        }

        public override void ExitNestedInterface([NotNull] XSharpParser.NestedInterfaceContext context)
        {
            interfacesCannotHaveTypes(context);
        }

        public override void ExitNestedStructure([NotNull] XSharpParser.NestedStructureContext context)
        {
            interfacesCannotHaveTypes(context);
        }
        public override void ExitDestructor([NotNull] XSharpParser.DestructorContext context)
        {
            if (context.XsOrigin is { } o)
            {
                var d = o.Red<XS.DestructorDeclarationSyntax>();
                CheckDestructor(context, d.Modifiers.Count > 0 ? ModifierTokens(o, d.Modifiers) : null, Block(o, d.Body), o.Token(d.DestructorKeyword),
                    d.ExpressionBody != null ? o.Context<XSharpParser.ExpressionContext>(d.ExpressionBody.Expression) : null);
                return;
            }
            CheckDestructor(context, context.Modifiers?._Tokens, context.StmtBlk, context.d1, context.ExpressionBody);
        }

        private void CheckDestructor(XSharpParser.DestructorContext context, IList<IToken> modifiers, XSharpParser.StatementBlockContext stmtBlk,
            IToken keyword, XSharpParser.ExpressionContext expressionBody)
        {
            if (HasToken(modifiers, XSharpParser.EXTERN))
            {
                if (stmtBlk?._Stmts?.Count > 0)
                {
                    _parseErrors.Add(new ParseErrorData(stmtBlk, ErrorCode.ERR_ExternHasBody, "Destructor"));
                }
            }
            if (context.isInInterface())
            {
                _parseErrors.Add(new ParseErrorData(keyword, ErrorCode.ERR_InterfacesCantContainConstructors));
            }
            CheckExpressionBodyStatements(expressionBody, stmtBlk);
        }

        public override void ExitParameter([NotNull] XSharpParser.ParameterContext context)
        {
            if (context.XsOrigin is { } o)
            {
                // __ARGLIST must be the last parameter
                var p = o.Red<global::XSharp.Syntax.ParameterSyntax>();
                // the parent is a ParameterList or the PropertyParameterList of a property or indexer
                if (o.Token(p.Identifier)?.Type == XSharpParser.ELLIPSIS && context.Parent is XSharpParserRuleContext { XsOrigin: { } lo })
                {
                    var ps = lo.Red<XS.BaseParameterListSyntax>().Parameters;
                    if (lo.Context<XSharpParser.ParameterContext>(ps[ps.Count - 1]) != context)
                    {
                        _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_VarargsLast));
                    }
                }
                return;
            }
            if (context.Ellipsis != null)
            {
                // the parameters of a property or indexer are in a PropertyParameterList
                var parameters = context.Parent is XSharpParser.PropertyParameterListContext propParams
                    ? propParams._Params
                    : ((XSharpParser.ParameterListContext)context.Parent)._Params;
                if (parameters.Last() != context)
                {
                    _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_VarargsLast));
                }
            }
        }

        public override void ExitFoxmemvar([NotNull] XSharpParser.FoxmemvarContext context)
        {
            if (!_options.HasOption(CompilerOption.MemVars, context, _pragmas))
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_DynamicVariablesNotAllowed));
            }
            if ((context.T.Type == XSharpParser.PARAMETERS || context.T.Type == XSharpParser.MEMVAR))
            {
                if (context.Amp != null)
                {
                    _parseErrors.Add(new ParseErrorData(context.Amp, ErrorCode.ERR_IdentifierExpected));
                }
                if (context.Expression != null)
                {
                    var type = context.T.Type == XSharpParser.PARAMETERS ? "Parameters" : "Memory Variables";
                    _parseErrors.Add(new ParseErrorData(context.Expression, ErrorCode.ERR_ParameterInit, type));
                }
            }
        }
        public override void ExitFoxmethod([NotNull] XSharpParser.FoxmethodContext context)
        {
            var (keyword, helpString, thisAccess, t1, t2) = XSharpTreeTransformationRT.FoxmethodClauses(context);
            if (helpString != null)
            {
                _parseErrors.Add(new ParseErrorData(helpString, ErrorCode.WRN_FoxUnsupportedClause, "HELPSTRING"));
            }
            if (thisAccess != null)
            {
                _parseErrors.Add(new ParseErrorData(thisAccess, ErrorCode.WRN_FoxUnsupportedClause, "THISACCESS"));
            }
            ValidateFuncProcEnd(keyword, t1, t2);
        }
        public override void ExitMethod([NotNull] XSharpParser.MethodContext context)
        {
            if (context.XsOrigin is { } o)
            {
                var m = o.Red<XS.MethodDeclarationSyntax>();
                CheckMethod(context, o.Token(m.Keyword), m.End != null ? o.Token(m.End.TrailingToken) : null,
                    m.Modifiers.Count > 0 ? ModifierTokens(o, m.Modifiers) : null,
                    m.Modifiers.Count > 0 ? o.Own<XSharpParser.MemberModifiersContext>(XsRole.Modifiers) : null, Block(o, m.Body), o.Token(m.Identifier).Text,
                    m.TypeParameterList != null || m.ConstraintClauses.Count > 0);
                return;
            }
            CheckMethod(context, context.T.Token, context.T2?.Token, context.Modifiers?._Tokens, context.Modifiers, context.StmtBlk, context.Sig.Id.GetText(),
                context.Sig != null && (context.Sig.TypeParameters != null || context.Sig._ConstraintsClauses?.Count > 0));
        }

        /// <summary>The modifier tokens of a declaration node.</summary>
        private static List<IToken> ModifierTokens(XsOrigin o, Microsoft.CodeAnalysis.SyntaxTokenList modifiers)
            => modifiers.Select(m => o.Token(m)).ToList();

        private static bool HasToken(IList<IToken> tokens, int type) => tokens != null && tokens.Any(t => t.Type == type);

        private void CheckMethod(XSharpParser.MethodContext context, IToken t, IToken t2, IList<IToken> modifiers, XSharpParser.MemberModifiersContext modifiersContext,
            XSharpParser.StatementBlockContext stmtBlk, string name, bool generic)
        {
            var isInInterface = context.isInInterface();
            var isExtern = HasToken(modifiers, XSharpParser.EXTERN);
            var isAbstract = HasToken(modifiers, XSharpParser.ABSTRACT);
            var hasbody = stmtBlk != null && stmtBlk._Stmts.Count > 0;
            if (t2 != null && t2.Type != t.Type)
            {
                _parseErrors.Add(new ParseErrorData(t2, ErrorCode.ERR_SyntaxError, t.Text));

            }
            //if (isInInterface && hasbody)
            // {
            //     _parseErrors.Add(new ParseErrorData(context.Sig.Id, ErrorCode.ERR_InterfaceMemberHasBody));
            // }
            //if (isInInterface && context.ClassId != null)
            //{
            //    _parseErrors.Add(new ParseErrorData(context.ClassId, ErrorCode.ERR_InterfacesCannotContainTypes));
            //}
            if (isInInterface && _options.VoInitAxitMethods)
            {
                if (string.Equals(name, "init", System.StringComparison.OrdinalIgnoreCase) ||
                    string.Equals(name, "axit", System.StringComparison.OrdinalIgnoreCase))
                {
                    _parseErrors.Add(new ParseErrorData(context.Start, ErrorCode.ERR_InterfacesCantContainConstructors));
                }
            }

            if (isAbstract)
            {
                if (isExtern)
                {
                    _parseErrors.Add(new ParseErrorData(modifiersContext, ErrorCode.ERR_AbstractAndExtern, "Method"));
                }
                if (hasbody)
                {
                    _parseErrors.Add(new ParseErrorData(stmtBlk, ErrorCode.ERR_AbstractHasBody, "Method"));
                }
            }
            else if (isExtern)
            {
                if (hasbody)
                {
                    _parseErrors.Add(new ParseErrorData(stmtBlk, ErrorCode.ERR_ExternHasBody, "Method"));
                }
            }
            if (t.Type == XSharpParser.ASSIGN || t.Type == XSharpParser.ACCESS)
            {
                // no type parameters on access and assign
                if (generic)
                {
                    _parseErrors.Add(new ParseErrorData(context, ErrorCode.Err_TypeParametersAccessAssign));
                }
            }
        }

        public override void ExitXppaccessors([NotNull] XSharpParser.XppaccessorsContext context)
        {
            if (_options.Dialect == XSharpDialect.XPP)
            {
                var accessors = XSharpTreeTransformationRT.XppAccessorTokens(context);
                var tokens = accessors.Where((t) => t.Type == XSharpParser.ACCESS);
                if (tokens.Count() > 1)
                {
                    _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_XPPAccessorCount, tokens.First().Text));
                }
                tokens = accessors.Where((t) => t.Type == XSharpParser.ASSIGN);
                if (tokens.Count() > 1)
                {
                    _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_XPPAccessorCount, tokens.First().Text));
                }
            }
        }

        public override void ExitXppclass([NotNull] XSharpParser.XppclassContext context)
        {
            if (_options.Dialect == XSharpDialect.XPP)
            {
                var parts = XSharpTreeTransformationRT.XppclassParts(context);
                if (parts.BaseTypes.Count == 1 && parts.From.Type != XSharpParser.SHARING)
                {
                    _parseErrors.Add(new ParseErrorData(context, ErrorCode.WRN_XPPSuperIVarsAlwaysShared));
                }
                if (parts.BaseTypes.Count > 1)
                {
                    _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_XPPMultipleInheritance));
                }
                if (parts.TypeParameters != null)
                {
                    NotInDialect(parts.TypeParameters, "Type parameters for Classes in XPP Syntax");
                }
                if (parts.Constraints?.Count > 0)
                {
                    NotInDialect(parts.Constraints.First(), "Type parameter constraints for Classes in XPP Syntax");
                }
            }
            else
            {
                // Should not happen, the XPP Class syntax only exists in the Xbase++ dialect
                NotInDialect(context, "Xbase++ CLASS Syntax");
            }
        }
        public override void ExitXppmethod([NotNull] XSharpParser.XppmethodContext context)
        {
            if (_options.Dialect != XSharpDialect.XPP)
            {
                NotInDialect(context, "Xbase++ METHOD Syntax");
            }
            var (expressionBody, statements) = XSharpTreeTransformationRT.XppMethodBody(context);
            CheckExpressionBodyStatements(expressionBody, statements);
        }
        public override void ExitXppinlineMethod([NotNull] XSharpParser.XppinlineMethodContext context)
        {
            if (_options.Dialect != XSharpDialect.XPP)
            {
                NotInDialect(context, "Xbase++ METHOD Syntax");
            }
            var (expressionBody, statements) = XSharpTreeTransformationRT.XppMethodBody(context);
            CheckExpressionBodyStatements(expressionBody, statements);
        }

        public override void ExitXppdeclareMethod([NotNull] XSharpParser.XppdeclareMethodContext context)
        {
            if (_options.Dialect == XSharpDialect.XPP)
            {
                var isIn = XSharpTreeTransformationRT.XppdeclareMethodParts(context).Is;
                if (isIn?.ChildCount > 0)
                {
                    _parseErrors.Add(new ParseErrorData(isIn, ErrorCode.WRN_XPPVarIsInNotSupported));
                }
            }
        }
        public override void ExitXppclassvars([NotNull] XSharpParser.XppclassvarsContext context)
        {
            if (_options.Dialect == XSharpDialect.XPP)
            {
                var parts = XSharpTreeTransformationRT.XppclassvarsParts(context);
                if (parts.Is?.ChildCount > 0)
                {
                    _parseErrors.Add(new ParseErrorData(parts.Is, ErrorCode.WRN_XPPVarIsInNotSupported));
                }
                if (parts.Shared != null)
                {
                    _parseErrors.Add(new ParseErrorData(parts.Shared, ErrorCode.WRN_XPPSharedIsDefault));
                }
            }
        }
        public override void ExitXppclassModifiers([NotNull] XSharpParser.XppclassModifiersContext context)
        {
            if (_options.Dialect == XSharpDialect.XPP)
            {
                foreach (var m in XSharpTreeTransformationRT.XppModifierTokens(context, context._Tokens))
                {
                    if (m.Type == XSharpParser.FREEZE)
                    {
                        _parseErrors.Add(new ParseErrorData(m, ErrorCode.WRN_XPPFreezeNotSupported));
                    }
                }
            }
        }

        public override void ExitRecoverBlock([NotNull] XSharpParser.RecoverBlockContext context)
        {
            NotInCore(context, "RECOVER USING block");
            var o = context.XsOrigin;
            var block = o != null ? Block(o, o.Red<XS.RecoverClauseSyntax>().Block) : context.StmtBlock;
            CheckEmptyBlock(context, block, "RECOVER block");
            return;
        }

        public override void ExitVostruct([NotNull] XSharpParser.VostructContext context)
        {
            if (!_options.Dialect.LikeVO())
            {
                NotInDialect(context, "VOSTRUCT");
            }
        }

        public override void ExitVounion([NotNull] XSharpParser.VounionContext context)
        {
            if (!_options.Dialect.LikeVO())
            {
                NotInDialect(context, "UNION");
            }
        }
        public override void ExitArrayOfType([NotNull] XSharpParser.ArrayOfTypeContext context)
        {
            if (!_options.XSharpRuntime)
            {
                NotInDialect(context, "ARRAY OF <type>");
            }
        }
        public override void ExitXbaseType([NotNull] XSharpParser.XbaseTypeContext context)
        {
            var token = context.XsOrigin != null ? context.XsOrigin.FirstToken : context.Token;
            NotInCore(context, token.Text);
            if (token.Type == XSharpParser.CURRENCY && _options.Dialect != XSharpDialect.Core && !_options.XSharpRuntime)
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_CurrencyTypeNotSupported));
            }
            return;
        }
        public override void ExitFoxtypedecl([NotNull] XSharpParser.FoxtypedeclContext context)
        {
            var (asToken, type) = XSharpTreeTransformationRT.FoxtypedeclParts(context);
            if (type != null && !(context.Parent is XSharpParser.FoxlparameterContext))
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.WRN_FoxUnsupportedClause, asToken.Text + type.SourceText));
            }
        }

        public override void ExitFoxclasslib([NotNull] XSharpParser.FoxclasslibContext context)
        {
            _parseErrors.Add(new ParseErrorData(context, ErrorCode.WRN_FoxUnsupportedClause, context.Of.Text + context.ClassLib.SourceText));
        }

        public override void ExitAliasedExpression([NotNull] XSharpParser.AliasedExpressionContext context)
        {
            // This rule, part of primary handles all aliased expressions
            NotInCore(context, "ALIAS(->) operator");
            return;
        }
        public override void ExitMacro([NotNull] XSharpParser.MacroContext context)
        {
            NotInCore(context, "MACRO compiler");
            return;
        }
        public override void ExitMacroName([NotNull] XSharpParser.MacroNameContext context)
        {
            NotInCore(context, "MACRO compiler");
            return;
        }
        public override void ExitAccessMemberLate([NotNull] XSharpParser.AccessMemberLateContext context)
        {
            NotInCore(context, "Late bound member access");
            return;
        }

        public override void ExitMemvardecl([NotNull] XSharpParser.MemvardeclContext context)
        {
            if (_options.Dialect == XSharpDialect.Core)
            {
                NotInCore(context, "Dynamic Memory Variables");
                return;
            }
        }
        public override void ExitMemvar([NotNull] XSharpParser.MemvarContext context)
        {
            if (!_options.HasOption(CompilerOption.MemVars, context, _pragmas))
            {
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_DynamicVariablesNotAllowed));
            }
            var (token, amp, _, arraySub, expression) = XSharpTreeTransformationRT.MemvarParts(context);
            if (expression != null && arraySub != null)
            {
                // can't have both an array specification and a initialization value
                _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_MemvarInit));
            }
            if (token.Type == XSharpParser.PARAMETERS || token.Type == XSharpParser.MEMVAR)
            {
                if (amp != null)
                {
                    _parseErrors.Add(new ParseErrorData(amp, ErrorCode.ERR_IdentifierExpected));
                }
                if (expression != null)
                {
                    var type = token.Type == XSharpParser.PARAMETERS ? "Parameters" : "Memory Variables";
                    _parseErrors.Add(new ParseErrorData(expression, ErrorCode.ERR_ParameterInit, type));
                }
            }
        }

        public override void ExitFilewidevar([NotNull] XSharpParser.FilewidevarContext context)
        {
            if (_options.Dialect == XSharpDialect.Core)
            {
                NotInCore(context, "Dynamic Memory Variables");
                return;
            }
            else
            {
                var parts = XSharpTreeTransformationRT.FilewidevarParts(context);
                if (!_options.HasOption(CompilerOption.MemVars, context, _pragmas) && parts.Token?.Type != XSharpParser.FIELD && parts.Names.Count > 0)
                {
                    _parseErrors.Add(new ParseErrorData(context, ErrorCode.ERR_DynamicVariablesNotAllowed));
                }
                foreach (var memvar in parts.XVars)
                {
                    var amp = XSharpTreeTransformationRT.MemvarParts(memvar).Amp;
                    if (amp != null)
                    {
                        _parseErrors.Add(new ParseErrorData(memvar, ErrorCode.ERR_UnexpectedCharacter, amp.Text));
                    }
                }
                foreach (var memvar in XSharpTreeTransformationRT.FilewideFoxVars(context))
                {
                    var amp = XSharpTreeTransformationRT.FoxmemvarParts(memvar).Amp;
                    if (amp != null)
                    {
                        _parseErrors.Add(new ParseErrorData(memvar, ErrorCode.ERR_UnexpectedCharacter, amp.Text));
                    }
                }
            }
        }

        /// <summary>The END statement's end of a type node: null without one.</summary>
        private static IToken TypeEnd(XsOrigin o, XS.EndClauseSyntax end) => end == null ? null : o.Token(end.Eos);

        public override void ExitClass_([NotNull] XSharpParser.Class_Context context)
        {
            IToken end, c, c2, r2;
            if (context.XsOrigin is { } o)
            {
                var t = o.Red<XS.TypeDeclarationSyntax>();
                end = TypeEnd(o, t.End);
                c = o.Token(t.Keyword);
                // END CLASS or END RECORD
                var trailing = t.End != null ? o.Token(t.End.TrailingToken) : null;
                r2 = trailing?.Type == XSharpParser.RECORD ? trailing : null;
                c2 = r2 == null ? trailing : null;
            }
            else
            {
                end = context.End;
                c = context.C;
                c2 = context.C2;
                r2 = context.R2;
            }
            checkMissingKeyword(end, context, "END CLASS");
            if (c == null && c2 != null)
            {
                // then the end must be END RECORD
                _parseErrors.Add(new ParseErrorData(c2, ErrorCode.ERR_UnexpectedToken, c2.Text));

            }
            if (c != null && r2 != null)
            {
                // then the end must be END RECORD
                _parseErrors.Add(new ParseErrorData(r2, ErrorCode.ERR_UnexpectedToken, r2.Text));
            }
        }
        public override void ExitInterface_([NotNull] XSharpParser.Interface_Context context)
        {
            var o = context.XsOrigin;
            checkMissingKeyword(o != null ? TypeEnd(o, o.Red<XS.TypeDeclarationSyntax>().End) : context.End, context, "END INTERFACE");
        }
        public override void ExitStructure_([NotNull] XSharpParser.Structure_Context context)
        {
            var o = context.XsOrigin;
            checkMissingKeyword(o != null ? TypeEnd(o, o.Red<XS.TypeDeclarationSyntax>().End) : context.End, context, "END STRUCTURE");
        }
        public override void ExitEnum_([NotNull] XSharpParser.Enum_Context context)
        {
            var o = context.XsOrigin;
            checkMissingKeyword(o != null ? TypeEnd(o, o.Red<XS.EnumDeclarationSyntax>().End) : context.End, context, "END [ENUM]");
        }

        public override void ExitNamespace_([NotNull] XSharpParser.Namespace_Context context)
        {
            if (context.XsOrigin is { } o)
            {
                var n = o.Red<XS.NamespaceDeclarationSyntax>();
                if (o.Token(n.BeginKeyword) != null)
                    checkMissingKeyword(TypeEnd(o, n.End), context, "END NAMESPACE");
                return;
            }
            if (context.BEGIN() != null)
                checkMissingKeyword(context.End, context, "END NAMESPACE");
        }

        public override void ExitClassvar([NotNull] XSharpParser.ClassvarContext context)
        {
            bool isDim = context.Dim != null;
            bool hasArraySub = context.ArraySub != null;
            bool isFixed = (context.Parent as XSharpParser.ClassvarsContext)?.Modifiers?._FIXED != null;
            if (isDim && !hasArraySub)
            {
                _parseErrors.Add(new ParseErrorData(context.DIM(), ErrorCode.ERR_ArrayInitializerExpected));
            }
            if (!isDim && hasArraySub && _options.Dialect == XSharpDialect.Core)
            {
                _parseErrors.Add(new ParseErrorData(context.ArraySub, ErrorCode.ERR_FeatureNotAvailableInDialect, "Indexed Class variable", _options.Dialect.ToString()));
            }
            if (!isDim && isFixed)
            {
                _parseErrors.Add(new ParseErrorData(context.Id, ErrorCode.ERR_SyntaxError, "DIM"));
            }
        }

        // we may want to produce an error here in the future
        public override void ExitPropertyParameterList([NotNull] XSharpParser.PropertyParameterListContext context)
        {
            if (context.XsOrigin is { } o)
            {
                var list = o.Red<XS.BaseParameterListSyntax>();
                var open = list is XS.BracketedParameterListSyntax bracketed ? bracketed.OpenBracketToken : ((XS.ParameterListSyntax)list).OpenParenToken;
                CheckPropertyParameterList(o.Token(open), list.Parameters.Count);
                return;
            }
            CheckPropertyParameterList(context.L, context._Params.Count);
        }

        private void CheckPropertyParameterList(IToken open, int count)
        {
            if (open.Type == XSharpLexer.LPAREN && count > 0)
            {
                _parseErrors.Add(new ParseErrorData(open, ErrorCode.WRN_PropertyParametersBrackets));
            }
        }

        public override void ExitProperty([NotNull] XSharpParser.PropertyContext context)
        {
            if (context.XsOrigin is { } o)
            {
                var p = o.Red<XS.PropertyDeclarationSyntax>();
                var auto = o.Token(p.AutoKeyword);
                var lineAccessors = new List<(XSharpParser.PropertyLineAccessorContext, bool)>();
                if (auto == null)
                {
                    foreach (var a in p.LineAccessors)
                    {
                        lineAccessors.Add((o.Context<XSharpParser.PropertyLineAccessorContext>(a), a.Expressions.Count == 0));
                    }
                }
                // a single line accessor has an expression or an expression list, never both: only AUTO and multi line properties have a body
                CheckProperty(context, p.Modifiers.Count > 0 ? ModifierTokens(o, p.Modifiers) : null,
                    p.Modifiers.Count > 0 ? o.Own<XSharpParser.MemberModifiersContext>(XsRole.Modifiers) : null,
                    auto != null || p.LineAccessors.Count == 0, p.ParameterList?.Parameters.Count ?? 0, lineAccessors, auto);
                return;
            }
            bool HasBody = (context.Auto != null || context.Multi != null);
            if (!HasBody)
            {
                foreach (var aCtx in context._LineAccessors)
                {
                    if (aCtx.Expr != null && aCtx.ExprList != null)
                    {
                        HasBody = true;
                    }
                }
            }
            var accessors = new List<(XSharpParser.PropertyLineAccessorContext, bool)>();
            foreach (var acc in context._LineAccessors)
            {
                accessors.Add((acc, acc.Expr == null && acc.ExprList == null));
            }
            CheckProperty(context, context.Modifiers?._Tokens, context.Modifiers, HasBody, context.ParamList?._Params.Count ?? 0, accessors, context.Auto);
        }

        /// <param name="lineAccessors">The single line accessors, each with whether it is empty (no expression).</param>
        private void CheckProperty(XSharpParser.PropertyContext context, IList<IToken> modifierTokens, XSharpParser.MemberModifiersContext modifiers,
            bool HasBody, int paramCount, IList<(XSharpParser.PropertyLineAccessorContext Accessor, bool Empty)> lineAccessors, IToken auto)
        {
            var isInInterface = context.isInInterface();
            var isExtern = HasToken(modifierTokens, XSharpLexer.EXTERN);
            var isAbstract = HasToken(modifierTokens, XSharpLexer.ABSTRACT);
            if (HasBody)
            {
                //if (isInInterface)
                //{
                //    _parseErrors.Add(new ParseErrorData(context.Start, ErrorCode.ERR_InterfaceMemberHasBody, "Property"));
                //}
                if (isExtern)
                {
                    _parseErrors.Add(new ParseErrorData(context.Start, ErrorCode.ERR_ExternHasBody, "Property"));
                }
                if (isAbstract)
                {
                    _parseErrors.Add(new ParseErrorData(context.Start, ErrorCode.ERR_AbstractHasBody, "Property"));
                }
            }

            if (isAbstract && isExtern)
            {
                _parseErrors.Add(new ParseErrorData(modifiers, ErrorCode.ERR_AbstractAndExtern));
            }
            if (!isAbstract && !isExtern && !isInInterface && paramCount > 0)
            {
                if (lineAccessors.Count != 0)
                {
                    foreach (var (acc, empty) in lineAccessors)
                    {
                        if (empty)
                        {
                            _parseErrors.Add(new ParseErrorData(acc, ErrorCode.ERR_AutoPropertyParameters));
                        }
                    }
                }
                else if (auto != null)
                {
                    _parseErrors.Add(new ParseErrorData(auto, ErrorCode.ERR_AutoPropertyParameters));
                }
            }
        }

        public override void ExitPropertyAccessor([NotNull] XSharpParser.PropertyAccessorContext context)
        {
            if (context.XsOrigin is { } o)
            {
                var a = o.Red<XS.AccessorDeclarationSyntax>();
                CheckPropertyAccessor(a.ExpressionBody != null ? o.Context<XSharpParser.ExpressionContext>(a.ExpressionBody.Expression) : null,
                    a.Body != null ? Block(o, a.Body) : null, o.Token(a.Keyword), a.End != null ? o.Token(a.End.TrailingToken) : null);
                return;
            }
            CheckPropertyAccessor(context.ExpressionBody, context.StmtBlk, context.Key, context.Key2);
        }

        private void CheckPropertyAccessor(XSharpParser.ExpressionContext expressionBody, XSharpParser.StatementBlockContext stmtBlk, IToken key, IToken key2)
        {
            CheckExpressionBodyStatements(expressionBody, stmtBlk);
            if (key2 != null && key2.Type != key.Type)
            {
                _parseErrors.Add(new ParseErrorData(key2, ErrorCode.ERR_UnExpectedExpected, key2.Text, key.Text));

            }
        }
        public override void ExitEventAccessor([NotNull] XSharpParser.EventAccessorContext context)
        {
            if (context.XsOrigin is { } o)
            {
                var a = o.Red<XS.AccessorDeclarationSyntax>();
                CheckExpressionBodyStatements(a.ExpressionBody != null ? o.Context<XSharpParser.ExpressionContext>(a.ExpressionBody.Expression) : null,
                    a.Body != null ? Block(o, a.Body) : null);
                return;
            }
            CheckExpressionBodyStatements(context.ExpressionBody, context.StmtBlk);
        }
        public override void ExitJumpStmt([NotNull] XSharpParser.JumpStmtContext context)
        {
            var o = context.XsOrigin;
            IToken key;
            if (o != null)
            {
                XSharpTreeTransformationCore.JumpParts(o, out var keyword, out _, out _);
                key = o.Token(keyword);
            }
            else
            {
                key = context.Key;
            }
            if (key.Type == XSharpParser.BREAK)
            {
                NotInCore(context, "BREAK statement");
            }
        }
        public override void ExitFoxexpressionStmt([NotNull] XSharpParser.FoxexpressionStmtContext context)
        {
            if (context.Eq != null && _options.Dialect != XSharpDialect.FoxPro)
            {
                NotInDialect(context, "= Command");
            }
        }
    }
}

