//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable

using System;
using System.Collections.Generic;
using Antlr4.Runtime;
using Antlr4.Runtime.Misc;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XP = LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;
using XS = XSharp.Syntax;
using XsNode = XSharp.Syntax.Bridge.XsNode;
using XsOrigin = XSharp.Syntax.Bridge.XsOrigin;

namespace Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax
{
    using System.Diagnostics;
    using Microsoft.CodeAnalysis.Syntax.InternalSyntax;
    using static LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;

    internal class XSharpTreeTransformationFox : XSharpTreeTransformationRT
    {
        protected TypeSyntax FoxarrayType => GenerateQualifiedName(XSharpQualifiedTypeNames.FoxArray);

        protected override XSharpTreeTransformationCore CreateWalker(XSharpParser parser)
        {
            return new XSharpTreeTransformationFox(parser, _options, _pool, _syntaxFactory, _fileName);
        }

        public XSharpTreeTransformationFox(XSharpParser parser, CSharpParseOptions options, SyntaxListPool pool,
                    ContextAwareSyntax syntaxFactory, string fileName) :
                    base(parser, options, pool, syntaxFactory, fileName)
        {

        }
        XP.FuncprocContext _defaultEntity = null;
        XP.FuncprocContext CreateDefaultEntity([NotNull] XP.FoxsourceContext context)
        {
            // Generate leading code for the file
            // Function needs at least an Id and a Statement Block
            // The rest is default
            var name = System.IO.Path.GetFileNameWithoutExtension(_fileName);
            var entity = new XP.EntityContext(context, 0);
            var func = new XP.FuncprocContext(entity, 0);
            var id = new XP.IdentifierContext(func, 0);
            var token = new XSharpToken(XP.FUNCTION, "FUNCTION");
            var sig = new XP.SignatureContext(func, 0)
            {
                Id = id
            };
            func.Sig = sig;
            token.Line = 1;
            token.Column = 1;
            func.T = new XP.FuncproctypeContext(func, 0)
            {
                Token = token
            };
            token = new XSharpToken(XP.ID, name)
            {
                Line = 1,
                Column = 1
            };
            id.Start = id.Stop = token;
            sig.AddChild(sig.Id);
            ExitIdentifier(id);    // Generate SyntaxToken
            if (string.Equals(name, _entryPoint, XSharpString.Comparison))
            {
                sig.Type = new XP.DatatypeContext(func, 0)
                {
                    Start = new XSharpToken(XP.AS, "AS"),
                    Stop = new XSharpToken(XP.VOID, "VOID")
                };
                sig.Type.Put(VoidType);
                sig.AddChild(sig.Type);
            }
            func.Attributes = new XP.AttributesContext(func, 0);
            func.Attributes.PutList(MakeCompilerGeneratedAttribute());
            func.StmtBlk = context.StmtBlk;
            context.StmtBlk.Parent = func;
            func.Start = func.StmtBlk.Start;
            func.Stop = func.StmtBlk.Stop;
            func.AddChild(func.Sig);
            func.AddChild(func.StmtBlk);
            _defaultEntity = func;
            return func;
        }
        public override void EnterFoxsource([NotNull] XP.FoxsourceContext context)
        {
            if (context.StmtBlk != null && context.StmtBlk._Stmts.Count > 0)
            {
                var func = CreateDefaultEntity(context);
                Entities.Push(func);
            }
            _enterSource(context);
        }
        public override void ExitFoxsource([NotNull] XP.FoxsourceContext context)
        {
            if (context.StmtBlk != null && context.StmtBlk._Stmts.Count > 0)
            {
                var func = _defaultEntity;
                ExitFuncproc(func);     // Generate function
                Entities.Pop();
                var entity = func.Parent as XP.EntityContext;
                entity.Start = func.Start;
                entity.Stop = func.Stop;
                entity.AddChild(func);
                ExitEntity(entity);
                context._Entities.Insert(0, entity);
            }

            _exitSource(context);
        }

        public override void EnterFilewidevar([NotNull] XP.FilewidevarContext context)
        {
            var foxVars = FilewideFoxVars(context);
            if (foxVars.Count == 0)
            {
                base.EnterFilewidevar(context);
                return;
            }
            foreach (var memvar in foxVars)
            {
                var parts = FoxmemvarParts(memvar);
                if (parts.Amp == null)
                {
                    var name = CleanVarName(parts.Id.GetText());
                    var mv = new MemVarFieldInfo(name, "M", memvar, filewidepublic: true)
                    {
                        IsPublic = true
                    };
                    AddFileWideVar(mv);
                }
            }
        }

        public override void EnterAccessMember([NotNull] AccessMemberContext context)
        {
            // do not assume an area when no Expr (inside WITH Block)
            var (expr, op, member) = context.XsOrigin != null ? AccessMemberParts(context.XsOrigin) : (context.Expr, context.Op, context.Name);
            if (expr != null && op.Type == XP.DOT
                && context.XParent is not XP.MethodCallContext
                && (FoxAreaName(expr) == "M" ||
                    _options.HasOption(CompilerOption.FoxCursorSupport, context, PragmaOptions)))
            {
                context.foxFlags |= XP.FoxFlags.MemberAccess;
                if (FoxAreaName(expr) == "M")
                {
                    // M.Name can be a parameter: register the access, so the locals for the
                    // Clipper calling convention parameters are generated (see EnterNameExpression)
                    RegisterParamAccess(member.GetText());
                }
                if (context.Parent is not AccessMemberContext && CurrentMember != null)
                {
                    var cb = GetCodeBlock(context);
                    var name = FoxAreaName(expr);
                    if (cb != null && cb.HasParameter(name))
                    {
                        ; // do nothing
                    }
                    else
                    {
                        var fld = CurrentMember.Data.GetField(name);
                        if (fld == null)
                        {
                            fld = CurrentMember.Data.AddField(name, "_UNKNOWN", context);
                        }
                    }
                }
            }
            base.EnterAccessMember(context);
        }

        /// <summary>The area name of a FoxPro member access: the expression before the dot in upper case, "" without one.</summary>
        private static string FoxAreaName(XP.ExpressionContext expr) => expr == null ? "" : expr.GetText().ToUpperInvariant();

        protected override void PutAccessMember(XP.AccessMemberContext context, XP.ExpressionContext exprContext, IToken op, XP.SimpleNameContext name)
        {
            base.PutAccessMember(context, exprContext, op, name);
            // FoxPro uses M. for Locals and memvars
            // We assume it is a local and then will later correct this inside Binder_Expressions.cs if we can't find the local
            if (context.foxFlags.HasFlag(XP.FoxFlags.MemberAccess) && FoxAreaName(exprContext) == "M")
            {
                context.foxFlags |= XP.FoxFlags.MPrefix;
                context.Put(name.Get<ExpressionSyntax>());
                if (CurrentMember != null && _options.HasOption(CompilerOption.MemVars, context, PragmaOptions))
                {
                    CurrentMember.Data.HasMemVars = true;
                }
            }
        }

        public override void ExitFoxexpressionStmt([NotNull] XP.FoxexpressionStmtContext context)
        {
            var exprs = FoxexpressionStmtExprs(context);
            context.SetSequencePoint(exprs[0].Start, exprs[0].Stop);
            var stmt = HandleExpressionStmt(exprs);
            context.Put(stmt);
        }

        public override void EnterFoxdimvar([NotNull] XP.FoxdimvarContext context)
        {
            var parts = FoxdimvarParts(context);
            if (parts.Id != null)
            {
                var name = CleanVarName(parts.Id.GetText());
                var alias = parts.T.Type == XP.LOCAL ? XSharpSpecialNames.LocalPrefix : XSharpSpecialNames.MemVarPrefix;
                CheckForFileWideVar(name, context, true);
                var field = findVar(name);
                if (field == null)
                {
                    AddAmpbasedMemvar(context, name, alias, amp: parts.Amp, parts.T);
                }
            }
        }

        public override void EnterFoxmemvar([NotNull] XP.FoxmemvarContext context)
        {
            if (CurrentMember == null || context.Parent is XP.FilewidevarContext)
            {
                return;
            }
            CurrentMember.Data.HasMemVars = true;
            var parts = FoxmemvarParts(context);
            var name = CleanVarName(parts.Id.GetText());
            AddAmpbasedMemvar(context, name, "M", amp: parts.Amp, parts.T);
        }
        public override void EnterFoxmemvardecl([NotNull] XP.FoxmemvardeclContext context)
        {
            // use the Enter call to declare the memory variables
            if (CurrentMember != null && FoxmemvardeclParts(context).T.Type == XP.PARAMETERS)
            {
                // Function must be clipper calling convention.
                var member = CurrentMember;
                member.Data.HasClipperCallingConvention = true;
                if (member.Data.HasDeclaredParameters)
                {
                    // trigger error message by setting both
                    // that way 2 x PARAMETERS or 2x LPARAMETERS will also trigger an error
                    member.Data.HasParametersStmt = true;
                    member.Data.HasLParametersStmt = true;
                }
                else
                {
                    member.Data.HasParametersStmt = true;
                }
            }
        }
        public override void EnterFoxlparameter([NotNull] XP.FoxlparameterContext context)
        {
            var prefix = XSharpSpecialNames.ClipperParamPrefix;
            var (t, paramName, _) = FoxlparameterParts(context);
            var name = CleanVarName(paramName.Id.GetText());
            addFieldOrMemvar(name, prefix, context, t);
        }
        public override void EnterFoxlparameters([NotNull] XP.FoxlparametersContext context)
        {
            if (CurrentMember == null)
            {
                return;
            }
            var member = CurrentMember;
            member.Data.HasClipperCallingConvention = true;
            if (member.Data.HasDeclaredParameters)
            {
                // trigger error message by setting both
                // that way 2 x PARAMETERS or 2x LPARAMETERS will also trigger an error
                member.Data.HasParametersStmt = true;
                member.Data.HasLParametersStmt = true;
            }
            else
            {
                member.Data.HasLParametersStmt = true;
            }
        }

        public override void ExitFoxdimvar([NotNull] XP.FoxdimvarContext context)
        {
            var parts = FoxdimvarParts(context);
            if (parts.Id != null && CurrentMember != null)
            {
                var name = parts.Id.GetText();
                CurrentMember.Data.HasMemVars = true;
                var field = findVar(name);
                if (field == null)
                {
                    AddAmpbasedMemvar(context, name, "M", amp: parts.Amp, parts.T);
                }
            }
        }

        public override void EnterKeywordsoft([NotNull] XP.KeywordsoftContext context)
        {
            base.EnterKeywordsoft(context);
            if (CurrentMember != null && context.Start.Type == XSharpLexer.THISFORM)
            {
                if (!_options.HasOption(CompilerOption.NoThisForm, context, PragmaOptions))
                {
                    CurrentMember.Data.HasThisForm = true;
                }
            }
        }
        // VFP: EXIT inside a TRY or CATCH block leaves the TRY structure (FINALLY still runs), not the enclosing loop.
        // Such an EXIT becomes "goto <label>", with the label placed just after the TRY statement.
        private HashSet<XP.TryStmtContext> _tryStmtsExited;
        private string ExitTryLabel(XP.TryStmtContext context)
        {
            return XSharpSpecialNames.ExitTryLabel + UniqueNameSuffix(context);
        }
        private XP.TryStmtContext FindTryForExit([NotNull] XP.JumpStmtContext context)
        {
            // Walk up to the nearest loop or TRY. Stop at a codeblock / lambda, and at a FINALLY block.
            Antlr4.Runtime.RuleContext child = context;
            var parent = context.Parent;
            while (parent != null)
            {
                switch (parent)
                {
                    case XP.WhileStmtContext:
                    case XP.ForStmtContext:
                    case XP.ForeachStmtContext:
                    case XP.RepeatStmtContext:
                    case XP.SwitchStmtContext:
                    case XP.CodeblockContext:
                    case XP.LocalfuncprocContext:
                        return null;
                    case XP.TryStmtContext tryStmt:
                        if (child == tryStmt.FinBlock)
                            return null;
                        return tryStmt;
                }
                child = parent;
                parent = parent.Parent;
            }
            return null;
        }
        private static bool HasLoopAround([NotNull] XP.TryStmtContext context)
        {
            // Is there a loop around the TRY in the same routine? Stop at a codeblock / lambda.
            for (var parent = context.Parent; parent != null; parent = parent.Parent)
            {
                switch (parent)
                {
                    case XP.WhileStmtContext:
                    case XP.ForStmtContext:
                    case XP.ForeachStmtContext:
                    case XP.RepeatStmtContext:
                        return true;
                    case XP.CodeblockContext:
                    case XP.LocalfuncprocContext:
                        return false;
                }
            }
            return false;
        }
        public override void ExitJumpStmt([NotNull] XP.JumpStmtContext context)
        {
            if (context.Key.Type == XP.EXIT)
            {
                var tryStmt = FindTryForExit(context);
                if (tryStmt != null)
                {
                    context.SetSequencePoint(context.end);
                    _tryStmtsExited ??= new HashSet<XP.TryStmtContext>();
                    _tryStmtsExited.Add(tryStmt);
                    var gotoStmt = _syntaxFactory.GotoStatement(
                        SyntaxKind.GotoStatement,
                        default,
                        SyntaxFactory.MakeToken(SyntaxKind.GotoKeyword),
                        null,
                        GenerateSimpleName(ExitTryLabel(tryStmt)),
                        SyntaxFactory.SemicolonToken);
                    if (HasLoopAround(tryStmt))
                    {
                        // Code that was written with the C# meaning of EXIT in mind expects that this leaves the loop
                        gotoStmt = gotoStmt.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.WRN_FoxExitInTry));
                    }
                    context.Put(gotoStmt);
                    return;
                }
            }
            base.ExitJumpStmt(context);
        }
        public override void ExitTryStmt([NotNull] XP.TryStmtContext context)
        {
            base.ExitTryStmt(context);
            if (_tryStmtsExited != null && _tryStmtsExited.Remove(context))
            {
                var labelStmt = _syntaxFactory.LabeledStatement(
                    null,
                    SyntaxFactory.MakeIdentifier(ExitTryLabel(context)),
                    SyntaxFactory.ColonToken,
                    GenerateEmptyStatement());
                labelStmt.XGenerated = true;
                // no block around the two statements, so the scope of the statements stays the same
                var stmts = _pool.Allocate<StatementSyntax>();
                stmts.Add(context.Get<StatementSyntax>());
                stmts.Add(labelStmt);
                context.PutList<StatementSyntax>(stmts);
                _pool.Free(stmts);
            }
        }

        public override void ExitCatchBlock([NotNull] XP.CatchBlockContext context)
        {
            base.ExitCatchBlock(context);
            // VFP: CATCH TO x stores a VFP Exception object in the variable x. This object has the .NET exception as
            // InnerException. CATCH x AS <type> and CATCH x (without TO) are not VFP syntax and use the .NET exception.
            // Generate
            //    catch (Exception <temp>) { x := __VfpException(<temp>); ... }
            // When x already exists (a LOCAL, PRIVATE, PUBLIC or parameter of this procedure), then x keeps the exception
            // after the CATCH block, like in VFP. Otherwise x is declared as a local in the CATCH block.
            // With a WHEN filter x must have its value before the filter expression is evaluated. Generate
            //    catch (Exception <temp>) when (__VfpCatchWhen(x := __VfpException(<temp>), <expression>)) { ... }
            // and when x does not exist, then x is declared with a pattern: __VfpException(<temp>) is <VFP Exception> x
            if (context.Id == null || context.Type != null)
                return;
            var hasTo = context.TO() != null;
            var hasWhen = context.whenexpr != null;
            // the name without the M. prefix; locals are registered as written in their declaration (with or without M.)
            var name = context.Id.Id.GetText();
            var field = findVar(name) ?? findVar("M." + name);
            var exists = field != null;
            if (exists && field.IsUnknown)
            {
                // x.Member (/fox3) in the CATCH block registered x as an unknown alias or variable. When undeclared
                // variables are allowed then the assignment creates a memory variable, otherwise declare a local.
                exists = _options.HasOption(CompilerOption.MemVars, context, PragmaOptions) &&
                    _options.HasOption(CompilerOption.UndeclaredMemVars, context, PragmaOptions);
            }
            if (!hasTo && (!exists || hasWhen))
                return;
            var clause = context.Get<CatchClauseSyntax>();
            var tempName = XSharpSpecialNames.LocalPrefix + "Catch" + UniqueNameSuffix(context);
            var decl = _syntaxFactory.CatchDeclaration(
                SyntaxFactory.OpenParenToken,
                GenerateQualifiedName(SystemQualifiedNames.Exception),
                SyntaxFactory.Identifier(tempName),
                SyntaxFactory.CloseParenToken);
            ExpressionSyntax value = GenerateSimpleName(tempName);
            if (hasTo)
            {
                value = GenerateMethodCall(XSharpQualifiedFunctionNames.VfpException, MakeArgumentList(MakeArgument(value)), true);
            }
            var filter = clause.Filter;
            var stmts = new List<StatementSyntax>();
            if (hasWhen)
            {
                ExpressionSyntax store;
                if (exists)
                {
                    store = MakeSimpleAssignment(GenerateSimpleName(name), value);
                }
                else
                {
                    store = _syntaxFactory.IsPatternExpression(
                        value,
                        SyntaxFactory.MakeToken(SyntaxKind.IsKeyword),
                        _syntaxFactory.DeclarationPattern(
                            GenerateQualifiedName(XSharpQualifiedTypeNames.VfpException),
                            _syntaxFactory.SingleVariableDesignation(context.Id.Get<SyntaxToken>())));
                }
                filter = _syntaxFactory.CatchFilterClause(
                    filter.WhenKeyword,
                    SyntaxFactory.OpenParenToken,
                    GenerateMethodCall(XSharpQualifiedFunctionNames.VfpCatchWhen,
                        MakeArgumentList(MakeArgument(store), MakeArgument(context.whenexpr.Get<ExpressionSyntax>())), true),
                    SyntaxFactory.CloseParenToken);
            }
            else if (exists)
            {
                stmts.Add(GenerateExpressionStatement(MakeSimpleAssignment(GenerateSimpleName(name), value), context));
            }
            else
            {
                stmts.Add(GenerateLocalDecl(name, _impliedType, value));
            }
            foreach (var stmt in clause.Block.Statements)
            {
                stmts.Add(stmt);
            }
            context.Put(_syntaxFactory.CatchClause(clause.CatchKeyword, decl, filter, MakeBlock(stmts)));
        }

        protected override void VisitLocalvar([NotNull] XP.LocalvarContext context)
        {
            // VFP: LOCAL laX[n] or laX(n), with or without AS <type>, declares a VFP array, exactly like
            // LOCAL ARRAY laX[n]. The type is only a hint in VFP and is ignored here too.
            // Without this, LOCAL laX[n] declared a VO ARRAY, so for example ALEN(laX, 1) did not compile (#1994).
            // LOCAL DIM laX[n] AS <type> (.NET array) and LOCAL laX AS ARRAY (no dimensions) are unchanged.
            if (_options.HasOption(CompilerOption.FoxArraySupport, context, PragmaOptions)
                && context.ArraySub != null && context.Dim == null && context.Const == null
                && context.Expression == null && context.ArraySub._ArrayIndex.Count <= 2
                && (context.Parent as XP.CommonLocalDeclContext)?.Static == null)
            {
                context.SetSequencePoint();
                var args = new List<ArgumentSyntax>();
                args.Add(MakeArgument(GenerateNIL()));
                foreach (var index in context.ArraySub._ArrayIndex)
                {
                    args.Add(MakeArgument(index.Get<ExpressionSyntax>()));
                }
                var initExpr = GenerateMethodCall(XSharpQualifiedFunctionNames.FoxRedim, MakeArgumentList(args.ToArray()), true);
                initExpr.XNode = context.ArraySub.LinkTarget();
                var eqvalue = _syntaxFactory.EqualsValueClause(SyntaxFactory.EqualsToken, initExpr);
                var vardecl = _syntaxFactory.VariableDeclarator(context.Id.Get<SyntaxToken>(), null, eqvalue);
                vardecl.XNode = context.LinkTarget();
                var variables = _pool.AllocateSeparated<VariableDeclaratorSyntax>();
                variables.Add(vardecl);
                var ldecl = _syntaxFactory.LocalDeclarationStatement(
                    attributeLists: default,
                    awaitKeyword: null,
                    usingKeyword: null,
                    default,
                    _syntaxFactory.VariableDeclaration(FoxarrayType, variables),
                    SyntaxFactory.SemicolonToken);
                _pool.Free(variables);
                context.Put(ldecl);
                return;
            }
            base.VisitLocalvar(context);
        }

        public override void EnterLocalvar([NotNull] XP.LocalvarContext context)
        {
            base.EnterLocalvar(context);
            // register the names of local variables as pseudo memvars because for FoxPro they are not really local
            //if (_options.HasOption(CompilerOption.FoxCursorSupport, context, PragmaOptions))
            {
                var name = context.Id.GetText();
                AddLocalName(name, context);
            }
        }
        public override void EnterImpliedvar([NotNull] XP.ImpliedvarContext context)
        {
            base.EnterImpliedvar(context);
            // register the names of local variables as pseudo memvars because for FoxPro they are not really local
            //if (_options.HasOption(CompilerOption.FoxCursorSupport, context, PragmaOptions))
            {
                var name = ImpliedvarId(context).GetText();
                AddLocalName(name, context);
            }
        }


        public override void EnterCodeblockParamList([NotNull] CodeblockParamListContext context)
        {
            base.EnterCodeblockParamList(context);
            if (_options.HasOption(CompilerOption.FoxCursorSupport, context, PragmaOptions))
            {
                // Register the parameters for the codeblock so we know their names later
                var cb = GetCodeBlock(context);
                if (cb != null)
                {
                    foreach (var id in context.XsOrigin != null ? CodeblockParamIds(context.XsOrigin) : context._Ids)
                    {
                        var name = id.GetText();
                        cb.AddParameter(name);
                    }
                }
            }
        }

        public override void EnterExplicitAnonymousFunctionParamList([NotNull] ExplicitAnonymousFunctionParamListContext context)
        {
            base.EnterExplicitAnonymousFunctionParamList(context);
            if (_options.HasOption(CompilerOption.FoxCursorSupport, context, PragmaOptions))
            {
                // Register the parameters for the codeblock so we know their names later
                var cb = GetCodeBlock(context);
                if (cb != null)
                {
                    foreach (var par in context.XsOrigin != null ? ExplicitParams(context.XsOrigin) : context._Params)
                    {
                        var id = par.XsOrigin != null ? ExplicitParamParts(par.XsOrigin).Id : par.Id;
                        var name = id.GetText();
                        cb.AddParameter(name);
                    }
                }
            }
        }
        public override void ExitNameExpression([NotNull] XP.NameExpressionContext context)
        {
            base.ExitNameExpression(context);
            string name = (context.XsOrigin != null ? SimpleNamePart(context.XsOrigin) : context.Name).GetText();
            ExpressionSyntax expr = context.Get<ExpressionSyntax>();
            // Check to see if the name is a field or Memvar, registered with the FIELD or MemVar statement
            if (!_options.HasOption(CompilerOption.NoThisForm, context, PragmaOptions)
                && context.Start.Type == XP.THISFORM)
            {
                // Translate to Xs$ThisForm
                if (CurrentMember != null && CurrentMember.Data.HasThisForm)
                {
                    expr = GenerateSimpleName(XSharpSpecialNames.ThisForm);
                    context.Put(expr);
                    return;
                }
            }

            if (context.IsInLambdaOrCodeBlock())
            {
                // Make sure parameters for codeblocks are not "touched"
                var cb = GetCodeBlock(context);
                if (cb != null && cb.HasParameter(name))
                {
                    expr = GenerateSimpleName(name);
                    context.Put(expr);
                    return;
                }
            }

            // SomeVar(1,2) Can also be a FoxPro array access

            var isMethodCall = false;
            var amc = context.XParent.XParent as XP.AccessMemberContext;
            var dotCall = false;
            if (amc != null)
            {
                var amcOp = amc.XsOrigin != null ? AccessMemberParts(amc.XsOrigin).Op : amc.Op;
                dotCall = amcOp.Type == XP.DOT;
                isMethodCall = dotCall && amc.XParent is XP.MethodCallContext;
            }
            if (!isMethodCall &&
                (_options.HasOption(CompilerOption.FoxArraySupport, context, PragmaOptions)))
            {
                MemVarFieldInfo fieldInfo = findVar(name);
                if (fieldInfo != null && dotCall)
                {
                    // for code that looks like this we do not want to change the expression
                    // Foo(1,2)
                    // even when Foo is a private because this can never be a assignment
                    if (!fieldInfo.IsField)
                    {
                        if (isMethodCall)
                        {
                            fieldInfo = null;
                        }
                    }
                    if (fieldInfo != null)
                    {
                        expr = MakeMemVarField(fieldInfo);
                    }
                }
            }
            context.Put(expr);
        }
        protected override void ImplementSpecialLocals(XP.IMemberWithBodyContext context, SyntaxListBuilder<StatementSyntax> stmts)
        {
            base.ImplementSpecialLocals(context, stmts);
            if (context.Data.HasThisForm)
            {
                // Add local Xs$ThisForm and assign the result of FindForm()
                var callfindForm = GenerateThisMethodCall(XSharpSpecialNames.FindForm, EmptyArgumentList());
                var thisformdecl = GenerateLocalDecl(XSharpSpecialNames.ThisForm, ObjectType, callfindForm);
                thisformdecl.XGenerated = true;
                stmts.Add(thisformdecl);
            }
        }
        public override void ExitFoxmemvardeclStmt([NotNull] XP.FoxmemvardeclStmtContext context)
        {
            context.PutList(FoxDeclPart(context, context.Decl).GetList<StatementSyntax>());
        }

        public override void ExitFoxdimvardeclStmt([NotNull] XP.FoxdimvardeclStmtContext context)
        {
            context.PutList(FoxDeclPart(context, context.Decl).GetList<StatementSyntax>());
        }

        public override void ExitFoxlparametersStmt([NotNull] XP.FoxlparametersStmtContext context)
        {
            context.PutList(FoxDeclPart(context, context.Decl).GetList<StatementSyntax>());
        }

        /*
                            // This includes array indices and optional type per name
        foxmemvardecl       :  T=( MEMVAR |PARAMETERS | PRIVATE | PUBLIC ) FoxVars+=foxmemvar[$T]  (COMMA FoxVars+=foxmemvar[$T])*  end=eos
                    ;

                             // For the variable list for Private and Public
                             // We have added the initializer that FoxPro does not have
        foxmemvar[IToken T] : (Amp=AMP)?  Id=varidentifierName
                            (Op=assignoperator Expression=expression)?
                            XT=foxtypedecl?  // is ignored in FoxPro too
                   ;

         */
        public override void ExitFoxmemvardecl([NotNull] XP.FoxmemvardeclContext context)
        {
            var (token, vars, end) = FoxmemvardeclParts(context);
            context.SetSequencePoint(end);
            var stmts = _pool.Allocate<StatementSyntax>();
            switch (token.Type)
            {
                case XP.MEMVAR:
                    // Handled in the Enter method
                    break;
                case XP.PARAMETERS:
                    int i = 0;
                    foreach (var memvar in vars)
                    {
                        // declare the memvar and fill it with the contents from the clipper params array
                        var name = memvar.GetText();
                        ++i;
                        var parts = FoxmemvarParts(memvar);
                        var varname = GetAmpBasedName(parts.Amp, parts.Id.Id);
                        var exp = GenerateMemVarDecl(memvar, varname, true);
                        exp.XNode = memvar.LinkTarget();
                        stmts.Add(GenerateExpressionStatement(exp, memvar, true));

                        var val = GenerateGetClipperParam(GenerateLiteral(i), context);
                        exp = GenerateMemVarPut(context, GenerateLiteral(name), val);
                        var stmt = GenerateExpressionStatement(exp, memvar);
                        memvar.Put(stmt);

                        stmts.Add(stmt);
                    }
                    break;
                case XP.PRIVATE:
                case XP.PUBLIC:
                    foreach (var memvar in vars)
                    {
                        // declare the private.
                        var parts = FoxmemvarParts(memvar);
                        var varname = GetAmpBasedName(parts.Amp, parts.Id.Id);
                        var exp = GenerateMemVarDecl(memvar, varname, token.Type == XP.PRIVATE);
                        exp.XNode = memvar.LinkTarget();
                        stmts.Add(GenerateExpressionStatement(exp, memvar));
                        ExpressionSyntax initializer = null;
                        if (parts.Expression != null)
                        {
                            // FoxPro does not have initializers. We support them
                            initializer = parts.Expression.Get<ExpressionSyntax>();
                        }
                        else if (parts.T.Type == XP.PUBLIC)
                        {
                            initializer = MakePublicInitializer(parts.Id.GetText());
                        }
                        if (initializer != null)
                        {
                            exp = GenerateMemVarPut(memvar, varname, initializer);
                            exp.XNode = memvar.LinkTarget();
                            stmts.Add(GenerateExpressionStatement(exp, memvar));
                        }
                    }
                    break;

                default:
                    Debug.Assert(false, "Unknown type in Foxmemvardecl", "Type = " + token.Text);
                    break;
            }
            // do not make a block, otherwise locals will be scoped to that block!
            context.PutList<StatementSyntax>(stmts);
            _pool.Free(stmts);
        }
        /*
                            // This includes array indices and optional type per name
        foxlocaldecl      :  T=LPARAMETERS Vars+=varidentifierName XT=xbasedecltype?
                        (COMMA Vars+=varidentifierName XT=xbasedecltype? )* end=eos
                    // This has names and optional ampersands
                    | T=LOCAL Ar=ARRAY DimVars += dimensionVar
                        (COMMA DimVars+=dimensionVar)*    end=eos
        */

        public override void ExitFoxdimvardecl([NotNull] XP.FoxdimvardeclContext context)
        {
            var (dimVars, end) = FoxdimvardeclParts(context);
            context.SetSequencePoint(end);
            var stmts = _pool.Allocate<StatementSyntax>();
            foreach (var dimvar in dimVars)
            {
                IList<StatementSyntax> dimstmts;
                var dimParts = FoxdimvarParts(dimvar);
                switch (dimParts.T.Type)
                {
                    case XP.DIMENSION:
                    case XP.DECLARE:
                        // call the runtime function to allocate the array
                        // when the array is a LOCAL then the local declaration will also be added to the stmts list returned
                        // all the statements will be 'anchored' to the foxdeclContext.
                        dimstmts = processDimensionVar(context, dimvar, isDynamic: true);
                        foreach (var stmt in dimstmts)
                        {
                            stmts.Add(stmt);
                        }
                        break;
                    case XP.LOCAL:
                        dimstmts = processDimensionVar(context, dimvar, isDynamic: false);
                        foreach (var stmt in dimstmts)
                        {
                            stmts.Add(stmt);
                        }
                        break;
                    case XP.PUBLIC:
                        // declare the public and initialize it with a FoxPro array
                        var varname = GetAmpBasedName(dimParts.Amp, dimParts.Id.Id);
                        var exp = GenerateMemVarDecl(dimvar, varname, false);
                        exp.XNode = dimvar.LinkTarget();
                        stmts.Add(GenerateExpressionStatement(exp, dimvar));
                        dimstmts = processDimensionVar(context, dimvar, isDynamic: true);
                        foreach (var stmt in dimstmts)
                        {
                            stmts.Add(stmt);
                        }

                        break;
                }
            }
            // do not make a block, otherwise locals will be scoped to that block!
            context.PutList<StatementSyntax>(stmts);
            _pool.Free(stmts);
        }

        public override void ExitFoxlparameters([NotNull] XP.FoxlparametersContext context)
        {
            var (_, parameters, end) = FoxlparametersParts(context);
            context.SetSequencePoint(end);
            var stmts = _pool.Allocate<StatementSyntax>();

            // list inside Vars
            if (CurrentEntity?.isScript() == true)
            {
                // Inside scripts we will create local variables for the LPARAMETERS like this
                var prc = (XSharpParserRuleContext)context;
                int p_i = 1;
                foreach (var p in parameters)
                {
                    var (_, paramName, xt) = FoxlparameterParts(p);
                    var name = paramName.Id.GetText();
                    var type = UsualType;
                    var xtType = xt != null ? FoxtypedeclParts(xt).Type : null;
                    if (xtType != null)
                    {
                        type = getDataType(xtType);
                    }

                    var decl = GenerateLocalDecl(name, type, GenerateGetClipperParam(GenerateLiteral(p_i), prc));
                    decl.XGenerated = true;
                    var variable = decl.Declaration.Variables[0];
                    variable.XGenerated = true;
                    stmts.Add(decl);
                    p_i++;
                }
            }
            // do not make a block, otherwise locals will be scoped to that block!
            context.PutList<StatementSyntax>(stmts);
            _pool.Free(stmts);
        }

        private IList<StatementSyntax> processDimensionVar(XSharpParserRuleContext context, XP.FoxdimvarContext dimVar, bool isDynamic)
        {
            var stmts = new List<StatementSyntax>();
            var (t, _, id, dimExpr, dims) = FoxdimvarParts(dimVar);
            if (id != null)
            {
                var name = CleanVarName(id.GetText());
                MemVarFieldInfo fieldInfo = findVar(name);
                if (t.Type == XSharpParser.LOCAL && fieldInfo == null)
                {
                    AddLocalName(name, context);
                }

                if (isDynamic && !_options.HasOption(CompilerOption.MemVars, context, PragmaOptions))
                {
                    var s = GenerateEmptyStatement();
                    s = s.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_DynamicVariablesNotAllowed));
                    s.XNode = dimVar.LinkTarget();
                    stmts.Add(s);
                    return stmts;
                }
                ArgumentListSyntax args;
                ArgumentSyntax arg1;
                ExpressionSyntax mcall;
                if (fieldInfo.IsLocal)
                {
                    if (!fieldInfo.IsCreated)
                    {
                        var decl = GenerateLocalDecl(name, FoxarrayType, GenerateLiteralNull());
                        decl.XNode = context.LinkTarget();
                        stmts.Add(decl);
                        fieldInfo.IsCreated = true;
                    }
                    if (fieldInfo.Context.Parent == context)
                    {
                        arg1 = MakeArgument(GenerateNIL());
                    }
                    else
                    {
                        arg1 = MakeArgument(GenerateSimpleName(name));
                    }
                }
                else
                {
                    arg1 = MakeArgument(GenerateLiteral(name));
                    args = MakeArgumentList(arg1);
                    mcall = GenerateMethodCall(XSharpQualifiedFunctionNames.MemVarGetSafe, args, true);
                    arg1 = MakeArgument(mcall);
                }
                var arg2 = MakeArgument(dims[0].Get<ExpressionSyntax>());
                if (dims.Count == 2)
                {
                    var arg3 = MakeArgument(dims[1].Get<ExpressionSyntax>());
                    args = MakeArgumentList(arg1, arg2, arg3);
                }
                else
                {
                    args = MakeArgumentList(arg1, arg2);
                }
                mcall = GenerateMethodCall(XSharpQualifiedFunctionNames.FoxRedim, args);
                mcall.XNode = dimVar.LinkTarget();
                ExpressionSyntax lhs;
                if (fieldInfo != null && !fieldInfo.IsLocal)
                {
                    lhs = MakeMemVarField(fieldInfo);
                }
                else
                {
                    lhs = GenerateSimpleName(name);
                }
                var ass = MakeSimpleAssignment(lhs, mcall);
                var stmt = GenerateExpressionStatement(ass, context);
                stmt.XNode = dimVar.LinkTarget();
                stmts.Add(stmt);
            }
            else
            {
                // something like DIMENSION this.Field(10)
                // needs to be translated to
                // this.Field := __FoxRedim(this.Field,10)
                var expr = dimExpr.Get<ExpressionSyntax>();
                var arg1 = MakeArgument(expr);
                var arg2 = MakeArgument(dims[0].Get<ExpressionSyntax>());
                ArgumentListSyntax args;
                if (dims.Count == 2)
                {
                    var arg3 = MakeArgument(dims[1].Get<ExpressionSyntax>());
                    args = MakeArgumentList(arg1, arg2, arg3);
                }
                else
                {
                    args = MakeArgumentList(arg1, arg2);
                }
                var mcall = GenerateMethodCall(XSharpQualifiedFunctionNames.FoxRedim, args);
                mcall.XNode = dimVar.LinkTarget();
                var ass = MakeSimpleAssignment(expr, mcall);
                var stmt = GenerateExpressionStatement(ass, context);
                stmt.XNode = dimVar.LinkTarget();
                stmts.Add(stmt);

            }
            return stmts;
        }

        public override void ExitFoxCastExpression([NotNull] XP.FoxCastExpressionContext context)
        {
            if (context.XsOrigin != null)
            {
                LowerFoxCast(context.XsNode);
                return;
            }
            // NULL and NOT NULL are accepted for compatibility and only affect SQL casts.
            var type = context.Target?.Get<ExpressionSyntax>() ?? GenerateLiteral(context.Type.Text);
            var args = MakeArgumentList(
                MakeArgument(context.Value.Get<ExpressionSyntax>()),
                MakeArgument(type),
                MakeArgument(context.Width?.Get<ExpressionSyntax>() ?? GenerateLiteral(-1)),
                MakeArgument(context.Decimals?.Get<ExpressionSyntax>() ?? GenerateLiteral(-1)));
            context.Put(GenerateMethodCall(ReservedNames.FoxCast, args));
        }

        /// <summary>The FoxPro CAST from the new parser's tree: the call that <see cref="ExitFoxCastExpression"/> generates.</summary>
        private void LowerFoxCast(XsNode n)
        {
            var o = n.Origin;
            var fc = o.Red<XS.FoxCastExpressionSyntax>();
            var type = o.NodeOpt(fc.Target)?.Get<ExpressionSyntax>() ?? GenerateLiteral(FoxCastType(o).Text);
            var args = MakeArgumentList(
                MakeArgument(o.Node(fc.Expression).Get<ExpressionSyntax>()),
                MakeArgument(type),
                MakeArgument(o.NodeOpt(fc.TypeWidth)?.Get<ExpressionSyntax>() ?? GenerateLiteral(-1)),
                MakeArgument(o.NodeOpt(fc.Decimals)?.Get<ExpressionSyntax>() ?? GenerateLiteral(-1)));
            n.Put(GenerateMethodCall(ReservedNames.FoxCast, args));
        }

        /// <summary>The type name of a FoxPro CAST node, null when an expression gives the type (<c>CAST(x AS (cType))</c>).</summary>
        internal static IToken FoxCastType(XsOrigin o)
        {
            var type = o.Red<XS.FoxCastExpressionSyntax>().TypeToken;
            return type.Node != null ? o.Token(type) : null;
        }

        protected override void PutMethodCall(XP.MethodCallContext context, XP.ExpressionContext exprContext, XP.ArgumentListContext argListContext)
        {
            var expr = exprContext.Get<ExpressionSyntax>();
            if (expr is IdentifierNameSyntax ins)
            {
                var name = ins.Identifier.Text.ToUpperInvariant();
                if (name == XSharpIntrinsicNames.VarType && !context.Start.Text.StartsWith("@@", StringComparison.Ordinal))
                {
                    var args = (argListContext?.Get<ArgumentListSyntax>() ?? EmptyArgumentList()).Arguments;
                    if (args.Count is 1 or 2)
                    {
                        // Defer only the value so the runtime can handle missing variables and aliases.
                        var lambda = _syntaxFactory.ParenthesizedLambdaExpression(default, default, null, EmptyParameterList(),
                            SyntaxFactory.MakeToken(SyntaxKind.EqualsGreaterThanToken), null, args[0].Expression);
                        var block = MakeArgument(MakeCastTo(CodeblockType, lambda));
                        var arguments = args.Count == 1 ? MakeArgumentList(block) : MakeArgumentList(block, args[1]);
                        context.Put(GenerateMethodCall(ReservedNames.VfpVarType, arguments));
                        return;
                    }
                }
                if (name == XSharpIntrinsicNames.DoDefault)
                {
                    var entity = CurrentMember;
                    name = entity.ShortName;
                    var super = GenerateSuper();
                    var member = MakeSimpleMemberAccess(super, GenerateSimpleName(name));
                    ArgumentListSyntax argList;
                    if (argListContext != null)
                    {
                        argList = argListContext.Get<ArgumentListSyntax>();
                    }
                    else
                    {
                        if (entity.Data.HasClipperCallingConvention)
                            argList = MakeArgumentList(MakeArgument(GenerateSimpleName(XSharpSpecialNames.ClipperArgs)));
                        else
                            argList = EmptyArgumentList();
                    }
                    expr = _syntaxFactory.InvocationExpression(member, argList);
                    context.Put(expr);
                    return;
                }
            }
            // all other method names or syntaxes
            base.PutMethodCall(context, exprContext, argListContext);
            return;
        }
        protected override void PutArrayAccess(XP.ArrayAccessContext context, XP.ExpressionContext exprContext, XP.BracketedArgumentListContext argListContext)
        {
            // FoxPro allows [] for method calls: oCollection.Remove[1]
            // Here we handle the cases that cannot be an array element: a statement, and an argument by reference.
            // The binder decides about the other cases.
            if (exprContext.Get<ExpressionSyntax>() is MemberAccessExpressionSyntax member && argListContext != null)
            {
                var elements = argListContext.Get<BracketedArgumentListSyntax>();
                var items = new ArgumentSyntax[elements.Arguments.Count];
                for (int i = 0; i < items.Length; i++)
                {
                    items[i] = elements.Arguments[i];
                    if (items[i].Expression is PrefixUnaryExpressionSyntax { OperatorToken.Kind: SyntaxKind.AmpersandToken } byRef &&
                        byRef.XNode.ContextOf() is XP.PrefixExpressionContext prefix && prefix.Op.Type == XP.ADDROF)
                    {
                        // @name, see also ExitNamedArgument
                        items[i] = _syntaxFactory.Argument(null, SyntaxFactory.MakeToken(SyntaxKind.RefKeyword, prefix.Op.Text), byRef.Operand);
                    }
                }
                var argList = MakeArgumentList(items);
                context.HasRefArguments = HasRefArguments(argList, context);
                if (context.HasRefArguments || context.Parent is XP.ExpressionStmtContext || context.Parent is XP.FoxexpressionStmtContext)
                {
                    context.Put(_syntaxFactory.InvocationExpression(member, argList));
                    return;
                }
            }
            base.PutArrayAccess(context, exprContext, argListContext);
        }
        public override void ExitFoxclsvars([NotNull] XP.FoxclsvarsContext context)
        {
            context.SetSequencePoint(FoxclassvarsParts(FoxMemberPart(context, context.Member)).End);
        }
        public override void ExitFoxclsmethod([NotNull] XP.FoxclsmethodContext context)
        {
            var member = FoxMemberPart(context, context.Member);
            context.SetSequencePointToEos(FoxmethodParts(member).End);
            context.Put(member.Get<MemberDeclarationSyntax>());
        }
        public override void ExitFoxclsctor([NotNull] XP.FoxclsctorContext context)
        {
            context.SetSequencePoint(context.Member.end);
            context.Put(context.Member.Get<MemberDeclarationSyntax>());
        }
        public override void ExitFoxclsdtor([NotNull] XP.FoxclsdtorContext context)
        {
            context.SetSequencePoint(context.Member.end);
            context.Put(context.Member.Get<MemberDeclarationSyntax>());
        }

        public override void ExitFoxclsfield([NotNull] XP.FoxclsfieldContext context)
        {
            var member = FoxMemberPart(context, context.Member);
            context.SetSequencePoint(FoxfieldParts(member).End);
            context.Put(member.Get<MemberDeclarationSyntax>());
        }

        public override void EnterFoxclass([NotNull] XP.FoxclassContext context)
        {
            ClassEntities.Push(CreateClassEntities());

        }


        public override void ExitFoxaddobject([NotNull] XP.FoxaddobjectContext context)
        {
            var member = FoxMemberPart(context, context.Member);
            context.SetSequencePoint(FoxaddobjectclauseParts(member).End);
            context.Put(member.Get<MemberDeclarationSyntax>());
        }
        public override void ExitFoxaddobjectclause([NotNull] XP.FoxaddobjectclauseContext context)
        {
            var parts = FoxaddobjectclauseParts(context);
            var datatype = parts.Type.Get<TypeSyntax>();
            var name = parts.Id.GetText();
            var init = createAddObject(context);
            var prop = createProperty(context, name, datatype, parts.Modifiers, parts.Attributes, init);
            context.Put(prop);
        }

        public ExpressionSyntax createAddObject(XP.FoxaddobjectclauseContext context)
        {
            InitializerExpressionSyntax init = null;
            var parts = FoxaddobjectclauseParts(context);
            if (parts.FieldsInits.Count > 0)
            {
                init = _syntaxFactory.InitializerExpression(
                    SyntaxKind.ObjectInitializerExpression,
                    SyntaxFactory.OpenBraceToken,
                    MakeSeparatedList<ExpressionSyntax>(parts.FieldsInits),
                    SyntaxFactory.CloseBraceToken);

            }
            return CreateObject(parts.Type.Get<TypeSyntax>(), EmptyArgumentList(), init);
        }

        public override void ExitFoxclassvars([NotNull] XP.FoxclassvarsContext context)
        {
            context.PutUnlinked(createClassVars(context, null));
        }

        private List<MemberDeclarationSyntax> createClassVars(XP.FoxclassvarsContext context, Dictionary<string, XP.FoxfieldContext> fieldInits)
        {
            var parts = FoxclassvarsParts(context);
            var list = new List<MemberDeclarationSyntax>();
            foreach (var varCtx in parts.Vars)
            {
                string varName = varCtx.GetText();
                XP.DatatypeContext dataType = parts.DataType;
                ExpressionSyntax init = null;
                if (fieldInits != null && fieldInits.TryGetValue(varName, out var fieldInit))
                {
                    var fieldParts = FoxfieldParts(fieldInit);
                    init = FoxfieldinitializerParts(fieldParts.Initializer).Expr.Get<ExpressionSyntax>();
                    dataType ??= fieldParts.DataType;
                }
                var varType = getDataType(dataType);
                varType.XCanBeVoStruct = true;
                if (parts.Fld != null)
                {
                    var fielddecl = createField(varCtx, varName, varType, parts.Modifiers, parts.Attributes, init);
                    fielddecl.XNode = context.LinkTarget();
                    list.Add(fielddecl);
                }
                else
                {
                    var propdecl = createProperty(varCtx, varName, varType, parts.Modifiers, parts.Attributes, init);
                    propdecl.XNode = context.LinkTarget();
                    list.Add(propdecl);
                }
            }
            return list;
        }

        public override void EnterFoxmethod([NotNull] XP.FoxmethodContext context)
        {
            if (context.XsOrigin != null)
            {
                var (parameters, convention, returnType) = ClipperInputs(context.XsOrigin);
                Check4ClipperCC(context, parameters, convention, returnType);
            }
            else
            {
                Check4ClipperCC(context, context.Sig.ParamList?._Params, context.Sig.CallingConvention?.Convention, context.Sig.Type);
            }
            var parts = FoxmethodParts(context);
            var name = parts.Name.ToUpperInvariant();
            if (name == "INIT" && parts.ParamCount == 0)
            {
                context.Data.HasClipperCallingConvention = true;
            }
            else if (name.EndsWith("_ASSIGN"))
            {
                context.Data.HasClipperCallingConvention = false;
                context.Data.HasTypedParameter = true;          // this will set all missing types to USUAL
                context.Data.MustBeVoid = true;
                context.RealType = XP.ASSIGN;
                context.Data.IsProperty = true;
            }
            else if (name.EndsWith("_ACCESS"))
            {
                context.Data.HasClipperCallingConvention = false;
                context.Data.HasTypedParameter = true;          // this will set all missing types to USUAL
                context.RealType = XP.ACCESS;
                context.Data.IsProperty = true;
            }
            else
            {
                context.RealType = XP.METHOD;
            }
            CheckVirtualOverride(context, parts.ModifierTokens);
        }

        public override void ExitFoxmethod([NotNull] XP.FoxmethodContext context)
        {
            var parts = FoxmethodParts(context);
            context.SetSequencePoint(parts.Keyword, parts.End.Stop);
            var idName = parts.Id.Get<SyntaxToken>();
            var mods = parts.Modifiers?.GetList<SyntaxToken>() ?? DefaultMethodModifiers(context, parts.TypeParameters != null);
            var isExtern = mods.Any((int)SyntaxKind.ExternKeyword);
            var isAbstract = mods.Any((int)SyntaxKind.AbstractKeyword);
            var isStatic = mods.Any((int)SyntaxKind.StaticKeyword);
            var hasNoBody = isExtern || isAbstract || parts.ExpressionBody != null;
            var mName = idName.Text;
            if (mName.EndsWith("_ACCESS", StringComparison.OrdinalIgnoreCase))
            {
                mName = mName.Substring(0, mName.Length - "_ACCESS".Length);
            }
            else if (mName.EndsWith("_ASSIGN", StringComparison.OrdinalIgnoreCase))
            {
                mName = mName.Substring(0, mName.Length - "_ASSIGN".Length);
            }
            idName = SyntaxFactory.MakeIdentifier(mName);
            var attributes = getAttributes(parts.Attributes);
            bool hasExtensionAttribute = false;
            if (context.Data.IsProperty)
            {
                var vomods = _pool.Allocate();
                vomods.Add(SyntaxFactory.MakeToken(SyntaxKind.PrivateKeyword));
                if (mods.Any((int)SyntaxKind.StaticKeyword))
                    vomods.Add(SyntaxFactory.MakeToken(SyntaxKind.StaticKeyword));
                if (mods.Any((int)SyntaxKind.UnsafeKeyword))
                    vomods.Add(SyntaxFactory.MakeToken(SyntaxKind.UnsafeKeyword));
                mods = vomods.ToList<SyntaxToken>();
                _pool.Free(vomods);
            }
            if (!isExtern)
            {
                isExtern = hasDllImport(attributes);
                hasNoBody = hasNoBody || isExtern;
            }
            if (isExtern && !mods.Any((int)SyntaxKind.ExternKeyword))
            {
                // Add Extern Keyword to modifiers
                var m1 = _pool.Allocate();
                m1.AddRange(mods);
                if (!m1.Any((int)SyntaxKind.ExternKeyword))
                    m1.Add(SyntaxFactory.MakeToken(SyntaxKind.ExternKeyword));
                mods = m1.ToList<SyntaxToken>();
                _pool.Free(m1);
            }
            var parameters = getParameters(parts.ParamList);
            var body = hasNoBody ? null : processEntityBody(context);
            var expressionBody = GetExpressionBody(parts.ExpressionBody);
            var returntype = parts.ReturnType?.Get<TypeSyntax>();
            if (returntype == null)
            {
                if (context.RealType == XP.ASSIGN)
                {
                    returntype = VoidType;
                }
                else  // method and access
                {
                    returntype = _getMissingType();
                    returntype.XNode = context.LinkTarget();
                }
            }
            else
            {
                returntype.XCanBeVoStruct = true;
            }
            var oldbody = body;
            ImplementClipperAndPSZ(context, ref attributes, ref parameters, ref body, ref returntype);
            if (body != oldbody)
            {
                parts.StmtBlk.Put(body);
            }
            if (context.RealType == XP.ASSIGN)
            {
                // Assign does not need a return.
                // So do not add missing returns
                returntype = VoidType;
            }
            else if (parts.StmtBlk != null && !hasNoBody)
            {
                body = AddMissingReturnStatement(body, parts.StmtBlk, returntype, warning: parts.Keyword.Type != XP.PROCEDURE);
            }
            MemberDeclarationSyntax m = _syntaxFactory.MethodDeclaration(
                attributeLists: attributes,
                modifiers: mods,
                returnType: returntype,
                explicitInterfaceSpecifier: null,
                identifier: idName,
                typeParameterList: getTypeParameters(parts.TypeParameters),
                parameterList: parameters,
                constraintClauses: getTypeConstraints(parts.Constraints),
                body: body,
                expressionBody: expressionBody,
                semicolonToken: (!hasNoBody && parts.StmtBlk != null) ? null : SyntaxFactory.SemicolonToken);
            if (hasExtensionAttribute)
            {
                m = m.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_ExplicitExtension));
            }
            bool separateMethod = false;
            context.Put(m);
            if (context.Data.IsProperty && !separateMethod)
            {
                if (context.Data.HasClipperCallingConvention && parts.CC != null)
                {
                    m = m.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(
                                    ErrorCode.ERR_NoClipperCallingConventionForAccessAssign));
                }
                context.Put(m);
                ClassEntities.Peek().AddVoPropertyAccessor(context, context.RealType, idName, isStatic);
            }
        }
        public override void ExitFoxclass([NotNull] XP.FoxclassContext context)
        {
            var fieldNames = new List<string>();
            var members = _pool.Allocate<MemberDeclarationSyntax>();
            var generated = ClassEntities.Pop();
            var parts = FoxclassParts(context);
            var mods = parts.Modifiers?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility();
            context.TypeData.Partial = mods.Any((int)SyntaxKind.PartialKeyword);
            var baseTypes = _pool.AllocateSeparated<BaseTypeSyntax>();
            var baseType = parts.BaseType?.Get<TypeSyntax>();
            if (baseType != null)
            {
                baseTypes.Add(_syntaxFactory.SimpleBaseType(baseType));
            }
            if (generated.Members.Count > 0)
            {
                members.AddRange(generated.Members);
            }
            if (generated.VoProperties != null)
            {
                foreach (var vop in generated.VoProperties.Values)
                {
                    var prop = GenerateVoProperty(vop, context);
                    if (prop != null)
                        members.Add(prop);
                }
            }
            // A property can be declared and initialized on separate lines:
            //    PROTECTED Name
            //    Name = "value"
            // Collect the initializers. When there is more than one for the same name then the last one is used, like in VFP
            var fieldInits = new Dictionary<string, XP.FoxfieldContext>(StringComparer.OrdinalIgnoreCase);
            foreach (var mCtx in parts.Members)
            {
                if (mCtx is XP.FoxclsfieldContext cfi)
                {
                    var member = FoxMemberPart(cfi, cfi.Member);
                    fieldInits[FoxfieldinitializerParts(FoxfieldParts(member).Initializer).Name.GetText()] = member;
                }
            }
            // Collect list of FieldNames from clsvarscontext to prevent generating properties twice
            foreach (var mCtx in parts.Members)
            {
                if (mCtx is XP.FoxclsvarsContext fcfc)
                {
                    var mem = FoxMemberPart(fcfc, fcfc.Member);
                    foreach (var v in FoxclassvarsParts(mem).Vars)
                    {
                        fieldNames.Add(v.GetText().ToLowerInvariant());
                    }
                    if (fieldInits.Count > 0)
                    {
                        mem.PutUnlinked(createClassVars(mem, fieldInits));
                    }
                    if (mem.CsNode is List<MemberDeclarationSyntax> list)
                    {
                        foreach (var m1 in list)
                        {
                            members.Add(m1);
                        }
                    }
                }
            }

            // Do this after VOProps generation because GenerateVOProperty sets the members
            // for Access & Assign to NULL
            ConstructorDeclarationSyntax ctor = null;
            foreach (var mCtx in parts.Members)
            {
                if (mCtx is XP.FoxclsfieldContext cfi)
                {
                    var fld = FoxfieldinitializerParts(FoxfieldParts(FoxMemberPart(cfi, cfi.Member)).Initializer).Name.GetText();
                    if (!fieldNames.Contains(fld.ToLower()))
                    {
                        if (mCtx.CsNode != null)
                        {
                            members.Add(mCtx.Get<MemberDeclarationSyntax>());
                        }
                    }
                    else
                    {
                        // field is declared and initialized. No need to generate a second property or field.
                        // The initializer was added to the declaration above
                    }
                }
                else if (mCtx is XP.FoximplementsContext fic)
                {
                    var clause = FoxMemberPart(fic, fic.Member);
                    var type = FoximplementsclauseParts(clause).Type.Get<TypeSyntax>();
                    if (baseTypes.Count > 0)
                        baseTypes.AddSeparator(SyntaxFactory.CommaToken);
                    baseTypes.Add(_syntaxFactory.SimpleBaseType(type));

                }
                else if (mCtx is XP.FoxclsmethodContext cmc)
                {
                    if (FoxMemberPart(cmc, cmc.Member).CsNode is MemberDeclarationSyntax mds)
                    {
                        members.Add(mds);
                    }
                }
                else if (mCtx is XP.FoxaddobjectContext fac)
                {
                    var prop = fac.Get<MemberDeclarationSyntax>();
                    members.Add(prop);
                }
                else
                {
                    if (mCtx.CsNode is MemberDeclarationSyntax mds)
                    {
                        members.Add(mds);
                        if (mds is ConstructorDeclarationSyntax)
                        {
                            ctor = mds as ConstructorDeclarationSyntax;
                        }
                    }
                }
            }
            generated.Free();
            if (ctor != null)
            {
                var newlist = members.ToList();
                members.Clear();
                foreach (var mem in newlist)
                {
                    if (mem != ctor)
                    {
                        members.Add(mem);
                    }
                }

            }
            ctor = createConstructor(context, members, fieldNames, ctor);
            members.Add(ctor);
            var initProperties = createInitProperties(context, fieldInits);
            if (initProperties != null)
            {
                members.Add(initProperties);
            }
            MemberDeclarationSyntax m = _syntaxFactory.ClassDeclaration(
                attributeLists: getAttributes(parts.Attributes),
                modifiers: mods,
                keyword: SyntaxFactory.MakeToken(SyntaxKind.ClassKeyword),
                identifier: parts.Id.Get<SyntaxToken>(),
                typeParameterList: getTypeParameters(parts.TypeParameters),
                parameterList: null, //TODO nvk
                baseList: _syntaxFactory.BaseList(SyntaxFactory.ColonToken, baseTypes),
                constraintClauses: getTypeConstraints(parts.Constraints),
                openBraceToken: SyntaxFactory.OpenBraceToken,
                members: members,
                closeBraceToken: SyntaxFactory.CloseBraceToken,
                semicolonToken: null);
            _pool.Free(members);
            _pool.Free(baseTypes);
            if (parts.Namespace != null)
            {
                m = AddNameSpaceToMember(parts.Namespace, m);

            }
            else
            {
                m = (MemberDeclarationSyntax)CheckForConflictBetweenTypeNameAndNamespaceName(context, "CLASS", m);
            }

            context.Put(m);
            if (context.TypeData.Partial)
            {
                GlobalEntities.HasPartialType = true;
            }
        }

        /// <summary>
        /// In VFP "Name = value" in a subclass changes the value of the inherited property. We do not know the members of the base
        /// class here, so we generate the property AND a method that assigns the value to the inherited property:
        ///    PROTECTED OVERRIDE METHOD _InitProperties() AS VOID
        ///       SUPER:_InitProperties()
        ///       SELF:Name := value
        /// SourceMemberContainerTypeSymbol leaves out the property when a base class has it, and Binder.BindStatement() leaves out
        /// the assignment when no base class has it.
        /// </summary>
        private MemberDeclarationSyntax createInitProperties(XP.FoxclassContext context, Dictionary<string, XP.FoxfieldContext> fieldInits)
        {
            var parts = FoxclassParts(context);
            if (parts.BaseType == null || context.TypeData.Partial)
                return null;
            // Only properties with a visibility that can be combined with the inherited property
            static bool canInherit(XP.AttributesContext attributes, XP.ClassvarModifiersContext modifiers, LanguageService.SyntaxTree.IToken fld)
            {
                if (attributes != null || fld != null)
                    return false;
                if (modifiers != null)
                {
                    foreach (var token in XppModifierTokens(modifiers, modifiers._Tokens))
                    {
                        if (token.Type != XP.PROTECTED && token.Type != XP.PUBLIC && token.Type != XP.EXPORT)
                            return false;
                    }
                }
                return true;
            }
            var names = context.InheritableProperties;
            var excluded = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
            foreach (var member in parts.Members)
            {
                if (member is XP.FoxclsvarsContext vars)
                {
                    var varsParts = FoxclassvarsParts(FoxMemberPart(vars, vars.Member));
                    var ok = canInherit(varsParts.Attributes, varsParts.Modifiers, varsParts.Fld);
                    foreach (var v in varsParts.Vars)
                    {
                        (ok ? names : excluded).Add(v.GetText());
                    }
                }
                else if (member is XP.FoxclsfieldContext field)
                {
                    var fieldParts = FoxfieldParts(FoxMemberPart(field, field.Member));
                    var ok = canInherit(fieldParts.Attributes, fieldParts.Modifiers, fieldParts.Fld);
                    (ok ? names : excluded).Add(FoxfieldinitializerParts(fieldParts.Initializer).Name.GetText());
                }
                else if (member is XP.FoxclsmethodContext method)
                {
                    var name = FoxmethodParts(FoxMemberPart(method, method.Member)).Name;
                    if (string.Equals(name, XSharpSpecialNames.FoxInitProperties, StringComparison.OrdinalIgnoreCase))
                    {
                        // The class has its own version of the method
                        names.Clear();
                        return null;
                    }
                    if (name.EndsWith("_ACCESS", StringComparison.OrdinalIgnoreCase) || name.EndsWith("_ASSIGN", StringComparison.OrdinalIgnoreCase))
                    {
                        excluded.Add(name.Substring(0, name.Length - "_ACCESS".Length));
                    }
                }
            }
            names.ExceptWith(excluded);
            var stmts = new List<StatementSyntax>();
            foreach (var member in parts.Members)
            {
                if (member is XP.FoxclsfieldContext field)
                {
                    var fieldContext = FoxMemberPart(field, field.Member);
                    var (initName, initExpr) = FoxfieldinitializerParts(FoxfieldParts(fieldContext).Initializer);
                    var name = initName.GetText();
                    // The last value is used when there is more than one
                    if (names.Contains(name) && fieldInits[name] == fieldContext)
                    {
                        var assign = MakeSimpleAssignment(MakeSimpleMemberAccess(GenerateSelf(), GenerateSimpleName(name)),
                            initExpr.Get<ExpressionSyntax>());
                        var stmt = _syntaxFactory.ExpressionStatement(attributeLists: default, assign, SyntaxFactory.SemicolonToken);
                        stmt.XNode = field.LinkTarget();
                        stmts.Add(stmt);
                    }
                }
            }
            if (stmts.Count == 0)
                return null;
            var super = _syntaxFactory.InvocationExpression(
                MakeSimpleMemberAccess(GenerateSuper(), GenerateSimpleName(XSharpSpecialNames.FoxInitProperties)), EmptyArgumentList());
            var superStmt = _syntaxFactory.ExpressionStatement(attributeLists: default, super, SyntaxFactory.SemicolonToken);
            superStmt.XGenerated = true;
            stmts.Insert(0, superStmt);
            var attributeLists = _pool.Allocate<AttributeListSyntax>();
            GenerateAttributeList(attributeLists, SystemQualifiedNames.CompilerGenerated);
            var result = _syntaxFactory.MethodDeclaration(
                attributeLists: attributeLists,
                modifiers: TokenList(SyntaxKind.ProtectedKeyword, SyntaxKind.OverrideKeyword),
                returnType: _syntaxFactory.PredefinedType(SyntaxFactory.MakeToken(SyntaxKind.VoidKeyword)),
                explicitInterfaceSpecifier: null,
                identifier: SyntaxFactory.MakeIdentifier(XSharpSpecialNames.FoxInitProperties),
                typeParameterList: null,
                parameterList: EmptyParameterList(),
                constraintClauses: default,
                body: MakeBlock(stmts),
                expressionBody: null,
                semicolonToken: null);
            _pool.Free(attributeLists);
            result.XGenerated = true;
            return result;
        }

        private MemberDeclarationSyntax createField(XSharpParserRuleContext context, string fldName, TypeSyntax type, XP.ClassvarModifiersContext modifiers, XP.AttributesContext attributes, ExpressionSyntax initializer)
        {
            var mods = modifiers?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility(context.isInInterface());
            return createField(context, fldName, type, mods, attributes, initializer);
        }

        private MemberDeclarationSyntax createField(XSharpParserRuleContext context, string fldName, TypeSyntax type, SyntaxList<SyntaxToken> modifiers, XP.AttributesContext attributes, ExpressionSyntax initializer)
        {
            var list = MakeSeparatedList(GenerateVariable(fldName, initializer));
            var decl = _syntaxFactory.VariableDeclaration(type, list);
            var fdecl = _syntaxFactory.FieldDeclaration(
                                    attributeLists: getAttributes(attributes),
                                    modifiers: modifiers,
                                    declaration: decl,
                                    semicolonToken: SyntaxFactory.SemicolonToken);
            fdecl.XNode = context.LinkTarget();
            return fdecl;
        }


        private MemberDeclarationSyntax createProperty(XSharpParserRuleContext context, string fldName, TypeSyntax type, XP.ClassvarModifiersContext modifiers, XP.AttributesContext attributes, ExpressionSyntax initializer)
        {
            var accessors = new List<AccessorDeclarationSyntax>();
            EqualsValueClauseSyntax eqvalue = null;
            if (initializer != null)
            {
                eqvalue = _syntaxFactory.EqualsValueClause(SyntaxFactory.EqualsToken, initializer);
            }
            var getAccessor = _syntaxFactory.AccessorDeclaration(SyntaxKind.GetAccessorDeclaration,
                    default, default,
                    SyntaxFactory.MakeToken(SyntaxKind.GetKeyword),
                    null,
                    null,
                    SyntaxFactory.SemicolonToken);
            getAccessor.XNode = context.LinkTarget();
            getAccessor.XGenerated = true;
            accessors.Add(getAccessor);
            var setAccessor = _syntaxFactory.AccessorDeclaration(SyntaxKind.SetAccessorDeclaration,
                    default, default,
                    SyntaxFactory.MakeToken(SyntaxKind.SetKeyword),
                    null,
                    null,
                    SyntaxFactory.SemicolonToken);
            setAccessor.XNode = context.LinkTarget();
            setAccessor.XGenerated = true;
            accessors.Add(setAccessor);
            var id = SyntaxFactory.MakeIdentifier(fldName);
            var accessorList = MakeAccessorList(accessors);
            var mods = modifiers?.GetList<SyntaxToken>() ?? DefaultMethodModifiers(context, false);
            var prop = _syntaxFactory.PropertyDeclaration(
                   attributeLists: getAttributes(attributes),
                   modifiers: mods,
                   type: type,
                   explicitInterfaceSpecifier: null,
                   identifier: id,
                   accessorList: accessorList,
                   expressionBody: null,
                   initializer: eqvalue,
                   semicolonToken: SyntaxFactory.SemicolonToken);
            prop.XNode = context.LinkTarget();
            return prop;
        }

        public override void ExitFoxfield([NotNull] XP.FoxfieldContext context)
        {
            var parts = FoxfieldParts(context);
            TypeSyntax dt = getDataType(parts.DataType);
            var (initName, initExpr) = FoxfieldinitializerParts(parts.Initializer);
            string fieldName = initName.GetText();
            var init = initExpr.Get<ExpressionSyntax>();
            if (parts.Fld != null)
            {
                var flddecl = createField(context, fieldName, dt, parts.Modifiers, parts.Attributes, init);
                if (flddecl != null)
                {
                    context.Put(flddecl);
                }
            }
            else
            {
                var propdecl = createProperty(context, fieldName, dt, parts.Modifiers, parts.Attributes, init);
                if (propdecl != null)
                {
                    context.Put(propdecl);
                }
            }
        }

        private ConstructorDeclarationSyntax createConstructor(XP.FoxclassContext context, SyntaxListBuilder<MemberDeclarationSyntax> members,
            List<string> fieldNames, ConstructorDeclarationSyntax existingctor)
        {
            var stmts = new List<StatementSyntax>();
            var attributeLists = _pool.Allocate<AttributeListSyntax>();

            ParameterListSyntax initparams = EmptyParameterList();
            ConstructorDeclarationSyntax ctor = null;
            bool hasInit = false;
            var parts = FoxclassParts(context);
            foreach (var member in parts.Members)
            {
                if (member is XP.FoxclsmethodContext fm)
                {
                    // fetch parameters from procedure/function init, so they can be copied to the generated constructor
                    var method = FoxMemberPart(fm, fm.Member);
                    if (string.Equals(FoxmethodParts(method).Name, "init", StringComparison.OrdinalIgnoreCase))
                    {
                        var syntax = method.Get<MethodDeclarationSyntax>();
                        initparams = syntax.ParameterList;
                        attributeLists.AddRange(syntax.AttributeLists);
                        hasInit = true;
                    }
                }
                else if (member is XP.FoxaddobjectContext fac)
                {
                    // generate object creation and addobject call
                    // AddObject(SELF:Property)
                    var addobject = FoxMemberPart(fac, fac.Member);
                    var name = FoxaddobjectclauseParts(addobject).Id.GetText();
                    var prop = MakeSimpleMemberAccess(GenerateSelf(), GenerateSimpleName(name));
                    var arg1 = MakeArgument(GenerateLiteral(name));
                    var arg2 = MakeArgument(prop);
                    var mcall = GenerateThisMethodCall(XSharpSpecialNames.AddObject, MakeArgumentList(arg1, arg2));
                    var stmt = GenerateExpressionStatement(mcall, fac);
                    stmt.XNode = addobject.LinkTarget();
                    stmts.Add(stmt);

                }
            }
            if (stmts.Count > 0 || hasInit || existingctor != null)
            {
                var argList = new List<ArgumentSyntax>();
                for (int i = 0; i < initparams.Parameters.Count; i++)
                {
                    var par = initparams.Parameters[i];
                    argList.Add(MakeArgument(GenerateSimpleName(par.Identifier.Text)));
                }
                ArgumentListSyntax args = MakeArgumentList(argList.ToArray());
                if (existingctor != null)
                {
                    stmts.AddRange(existingctor.Body.Statements.Nodes);
                    var body = MakeBlock(stmts);
                    ctor = existingctor.Update(existingctor.AttributeLists, existingctor.Modifiers, existingctor.Identifier,
                        existingctor.ParameterList, existingctor.Initializer, body, existingctor.ExpressionBody, existingctor.SemicolonToken);
                }
                else
                {
                    var chain = _syntaxFactory.ConstructorInitializer(SyntaxKind.BaseConstructorInitializer,
                                                                        SyntaxFactory.ColonToken,
                                                                        SyntaxFactory.MakeToken(SyntaxKind.BaseKeyword),
                                                                        args
                                                                        );
                    var mods = TokenList(SyntaxKind.PublicKeyword);
                    var id = parts.Id.Get<SyntaxToken>();
                    GenerateAttributeList(attributeLists, SystemQualifiedNames.CompilerGenerated);
                    var body = MakeBlock(stmts);
                    ctor = _syntaxFactory.ConstructorDeclaration(attributeLists, mods, id, initparams, chain, body, null, null);
                    ctor.XGenerated = true;
                }
            }
            else
            {
                // Subclass without its own INIT: VFP calls the parent's INIT
                // with all the arguments passed to CREATEOBJECT(). Generate a
                // Clipper-calling-convention constructor that forwards
                // _ClipperArgs to the base class constructor, so the parent
                // INIT receives the arguments instead of getting NIL/empty.
                ParameterListSyntax pars = GetClipperParameters();
                var arg = MakeArgument(GenerateSimpleName(XSharpSpecialNames.ClipperArgs));
                ArgumentListSyntax args = MakeArgumentList(arg);
                var chain = _syntaxFactory.ConstructorInitializer(SyntaxKind.BaseConstructorInitializer,
                                                                    SyntaxFactory.ColonToken,
                                                                    SyntaxFactory.MakeToken(SyntaxKind.BaseKeyword),
                                                                    args
                                                                    );
                var mods = TokenList(SyntaxKind.PublicKeyword);
                var id = parts.Id.Get<SyntaxToken>();
                GenerateAttributeList(attributeLists, SystemQualifiedNames.CompilerGenerated);
                attributeLists.Add(MakeClipperCallingConventionAttribute(new List<ExpressionSyntax>()));
                var body = MakeBlock(stmts);
                ctor = _syntaxFactory.ConstructorDeclaration(attributeLists, mods, id, pars, chain, body, null, null);
                ctor.XGenerated = true;
            }
            _pool.Free(attributeLists);
            return ctor;
        }
        public override void EnterFoxdll([NotNull] XP.FoxdllContext context)
        {
            if (FoxdllParts(context).Params.Count > 0)
            {
                CurrentMember.Data.HasFormalParameters = true;
            }
        }

        TypeSyntax foxdllGetType(XSharpParser.DatatypeContext type)
        {
            TypeSyntax result;
            if (type != null)
            {
                result = type.GetText().ToLower() switch
                {
                    "integer" => IntType,
                    "single" => _syntaxFactory.PredefinedType(SyntaxFactory.MakeToken(SyntaxKind.FloatKeyword)),
                    "double" => _syntaxFactory.PredefinedType(SyntaxFactory.MakeToken(SyntaxKind.DoubleKeyword)),
                    "string" => StringType,
                    _ => type.Get<TypeSyntax>(),
                };
            }
            else
            {
                result = VoidType;
            }
            result.XCanBeVoStruct = true;
            return result;
        }

        public override void ExitFoxdllparam([NotNull] XP.FoxdllparamContext context)
        {

            var (attributes, paramType, address, paramName) = FoxdllparamParts(context);
            var attributeList = getAttributes(attributes);
            TypeSyntax type = foxdllGetType(paramType);  // handle integer, single, double etc.
            SyntaxList<SyntaxToken> modifiers = default;

            if (address != null)
            {
                SyntaxListBuilder list = _pool.Allocate();
                list.Add(SyntaxFactory.MakeToken(SyntaxKind.RefKeyword, address.Text));
                modifiers = list.ToList();
                _pool.Free(list);
            }
            var foxdll = context.Parent as XP.FoxdllContext;
            var pos = FoxdllParts(foxdll).Params.IndexOf(context) + 1;
            SyntaxToken id;
            if (paramName != null)
                id = paramName.Get<SyntaxToken>();
            else
                id = SyntaxFactory.MakeIdentifier("$param" + pos.ToString());

            var par = _syntaxFactory.Parameter(
                attributeLists: attributeList,
                modifiers: modifiers,
                type: type,
                identifier: id,
                @default: null);

            if (type == StringType && address != null)
            {
                par = par.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_FoxDeclareDLLStringByReference));
            }

            context.Put(par);
        }

        private AttributeSyntax foxdllImportAttribute(ExpressionSyntax dllExpr, ExpressionSyntax entrypointExpr)
        {
            AttributeArgumentSyntax charset;
            SyntaxToken id;
            id = SyntaxFactory.Identifier("Ansi");
            charset = _syntaxFactory.AttributeArgument(GenerateNameEquals("CharSet"), null,
                             MakeSimpleMemberAccess(GenerateQualifiedName(SystemQualifiedNames.CharSet),
                                  _syntaxFactory.IdentifierName(id)));
            var attribs = new List<AttributeArgumentSyntax>() { _syntaxFactory.AttributeArgument(null, null, dllExpr), charset };
            if (entrypointExpr != null)
            {
                attribs.Add(_syntaxFactory.AttributeArgument(GenerateNameEquals("EntryPoint"), null, entrypointExpr));
                attribs.Add(_syntaxFactory.AttributeArgument(GenerateNameEquals("ExactSpelling"), null, GenerateLiteral(true)));
            }
            else
            {
                attribs.Add(_syntaxFactory.AttributeArgument(GenerateNameEquals("ExactSpelling"), null, GenerateLiteral(false)));
            }
            attribs.Add(_syntaxFactory.AttributeArgument(GenerateNameEquals("SetLastError"), null, GenerateLiteral(true)));
            return _syntaxFactory.Attribute(
                name: GenerateQualifiedName(SystemQualifiedNames.DllImport),
                argumentList: MakeAttributeArgumentList(MakeSeparatedList(attribs.ToArray())));

        }

        public override void ExitFoxdll([NotNull] XP.FoxdllContext context)
        {
            // todo: declare and process attributes
            var parts = FoxdllParts(context);
            string dllName = parts.Dll.GetText();
            if (parts.Extension != null)
            {
                dllName += "." + parts.Extension.GetText();
            }

            ExpressionSyntax dllExpr = GenerateLiteral(dllName);
            SyntaxToken id = parts.Id.Get<SyntaxToken>();
            ExpressionSyntax entrypoint = null;
            // When the AS Alias=identifier clause is used then we want to use that as the Id of the function.
            if (parts.Alias != null)
            {
                id = parts.Alias.Get<SyntaxToken>();
                entrypoint = GenerateLiteral(parts.Id.GetText());
            }
            var returnType = foxdllGetType(parts.Type);// handle integer, single, double etc.

            ParameterListSyntax parameters;
            if (parts.Params.Count > 0)
            {
                var @params = _pool.AllocateSeparated<ParameterSyntax>();
                foreach (var paramCtx in parts.Params)
                {
                    if (@params.Count > 0)
                        @params.AddSeparator(SyntaxFactory.CommaToken);

                    var par = paramCtx.Get<ParameterSyntax>();
                    @params.Add(par);
                }
                parameters = _syntaxFactory.ParameterList(
                    SyntaxFactory.OpenParenToken,
                    @params,
                    SyntaxFactory.CloseParenToken);
                _pool.Free(@params);
            }
            else
            {
                parameters = EmptyParameterList();
            }
            var modifiers = parts.Modifiers?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility(false, SyntaxKind.StaticKeyword, SyntaxKind.ExternKeyword);
            var attributes = MakeSeparatedList(_unmanagedCodeAttribute(),
                                                foxdllImportAttribute(dllExpr, entrypoint)
                                              );
            var attList = MakeList(MakeAttributeList(target: null, attributes: attributes));

            context.Put(_syntaxFactory.MethodDeclaration(
                attributeLists: attList,
                modifiers: modifiers,
                returnType: returnType,
                explicitInterfaceSpecifier: null,
                identifier: id,
                typeParameterList: null,
                parameterList: parameters,
                constraintClauses: default(SyntaxList<TypeParameterConstraintClauseSyntax>),
                body: null,
                expressionBody: null,
                semicolonToken: SyntaxFactory.SemicolonToken));
        }

        public override void ExitFoxtextoutStmt([NotNull] XP.FoxtextoutStmtContext context)
        {
            var (b, text) = FoxtextoutParts(context);
            var sourceText = text.Text;
            var arg2 = GenerateLiteral(b.Type != XP.BACKBACKSLASH);
            var arg1 = GenerateLiteral(sourceText);
            var args = MakeArgumentList(MakeArgument(arg1), MakeArgument(arg2));
            var call = GenerateMethodCall(XSharpQualifiedFunctionNames.TextOut, args, true);
            var stmt = GenerateExpressionStatement(call, context);
            context.Put(stmt);
            return;
        }

        public override void ExitStatementBlock([NotNull] XP.StatementBlockContext context)
        {
            base.ExitStatementBlock(context);
            if (_options.HasOption(CompilerOption.MemVars, context, PragmaOptions) && CurrentMember != null)
            {
                // Make sure we have a privates level in case we want to
                // keep track of locals for the macro compiler or Type()
                CurrentMember.Data.HasMemVars = true;
            }
        }
    }
}
