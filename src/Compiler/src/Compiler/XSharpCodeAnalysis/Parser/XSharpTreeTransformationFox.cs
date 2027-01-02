//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable

using System;
using System.Collections.Generic;
using Antlr4.Runtime.Misc;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XP = LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;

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
            if (context._FoxVars.Count == 0)
            {
                base.EnterFilewidevar(context);
                return;
            }
            foreach (var memvar in context._FoxVars)
            {
                if (memvar.Amp == null)
                {
                    var name = CleanVarName(memvar.Id.GetText());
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
            if (context.Expr != null && context.Op.Type == XP.DOT
                && !context.IsStaticMethodCall
                && (context.AreaName == "M" ||
                    _options.HasOption(CompilerOption.FoxCursorSupport, context, PragmaOptions)))
            {
                context.foxFlags |= XP.FoxFlags.MemberAccess;
                if (context.AreaName == "M")
                {
                    // M.Name can be a parameter: register the access, so the locals for the
                    // Clipper calling convention parameters are generated (see EnterNameExpression)
                    RegisterParamAccess(context.Name.GetText());
                }
                if (context.Parent is not AccessMemberContext && CurrentMember != null)
                {
                    var cb = GetCodeBlock(context);
                    var name = context.AreaName;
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

        public override void ExitAccessMember([NotNull] XP.AccessMemberContext context)
        {
            base.ExitAccessMember(context);
            // FoxPro uses M. for Locals and memvars
            // We assume it is a local and then will later correct this inside Binder_Expressions.cs if we can't find the local
            if (context.foxFlags.HasFlag(XP.FoxFlags.MemberAccess) && context.AreaName == "M")
            {
                context.foxFlags |= XP.FoxFlags.MPrefix;
                context.Put(context.Name.Get<ExpressionSyntax>());
                if (CurrentMember != null && _options.HasOption(CompilerOption.MemVars, context, PragmaOptions))
                {
                    CurrentMember.Data.HasMemVars = true;
                }
            }
        }

        public override void ExitFoxexpressionStmt([NotNull] XP.FoxexpressionStmtContext context)
        {
            context.SetSequencePoint(context._Exprs[0].Start, context._Exprs[0].Stop);
            var stmt = HandleExpressionStmt(context._Exprs);
            context.Put(stmt);
        }

        public override void EnterFoxdimvar([NotNull] XP.FoxdimvarContext context)
        {
            if (context.Id != null)
            {
                var name = CleanVarName(context.Id.GetText());
                var alias = context.T.Type == XP.LOCAL ? XSharpSpecialNames.LocalPrefix : XSharpSpecialNames.MemVarPrefix;
                CheckForFileWideVar(name, context, true);
                var field = findVar(name);
                if (field == null)
                {
                    AddAmpbasedMemvar(context, name, alias, amp: context.Amp, context.T);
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
            var name = CleanVarName(context.Id.GetText());
            AddAmpbasedMemvar(context, name, "M", amp: context.Amp, context.T);
        }
        public override void EnterFoxmemvardecl([NotNull] XP.FoxmemvardeclContext context)
        {
            // use the Enter call to declare the memory variables
            if (CurrentMember != null && context.T.Type == XP.PARAMETERS)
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
            var name = CleanVarName(context.Name.Id.GetText());
            addFieldOrMemvar(name, prefix, context, context.T);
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
            if (context.Id != null && CurrentMember != null)
            {
                var name = context.Id.GetText();
                CurrentMember.Data.HasMemVars = true;
                var field = findVar(name);
                if (field == null)
                {
                    AddAmpbasedMemvar(context, name, "M", amp: context.Amp, context.T);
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
                initExpr.XNode = context.ArraySub;
                var eqvalue = _syntaxFactory.EqualsValueClause(SyntaxFactory.EqualsToken, initExpr);
                var vardecl = _syntaxFactory.VariableDeclarator(context.Id.Get<SyntaxToken>(), null, eqvalue);
                vardecl.XNode = context;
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
                ldecl.XNode = context;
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
                var name = context.Id.GetText();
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
                    foreach (var id in context._Ids)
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
                    foreach (var par in context._Params)
                    {
                        var name = par.Id.GetText();
                        cb.AddParameter(name);
                    }
                }
            }
        }
        public override void ExitNameExpression([NotNull] XP.NameExpressionContext context)
        {
            base.ExitNameExpression(context);
            string name = context.Name.GetText();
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
            if (amc != null)
            {
                isMethodCall = amc.IsStaticMethodCall;
            }
            if (!isMethodCall &&
                (_options.HasOption(CompilerOption.FoxArraySupport, context, PragmaOptions)))
            {
                MemVarFieldInfo fieldInfo = findVar(name);
                var dotCall = amc?.Op.Type == XP.DOT;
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
            context.PutList(context.Decl.GetList<StatementSyntax>());
        }

        public override void ExitFoxdimvardeclStmt([NotNull] XP.FoxdimvardeclStmtContext context)
        {
            context.PutList(context.Decl.GetList<StatementSyntax>());
        }

        public override void ExitFoxlparametersStmt([NotNull] XP.FoxlparametersStmtContext context)
        {
            context.PutList(context.Decl.GetList<StatementSyntax>());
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
            context.SetSequencePoint(context.end);
            var stmts = _pool.Allocate<StatementSyntax>();
            switch (context.T.Type)
            {
                case XP.MEMVAR:
                    // Handled in the Enter method
                    break;
                case XP.PARAMETERS:
                    int i = 0;
                    foreach (var memvar in context._FoxVars)
                    {
                        // declare the memvar and fill it with the contents from the clipper params array
                        var name = memvar.GetText();
                        ++i;
                        var varname = GetAmpBasedName(memvar.Amp, memvar.Id.Id);
                        var exp = GenerateMemVarDecl(memvar, varname, true);
                        exp.XNode = memvar;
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
                    foreach (var memvar in context._FoxVars)
                    {
                        // declare the private.
                        var varname = GetAmpBasedName(memvar.Amp, memvar.Id.Id);
                        var exp = GenerateMemVarDecl(memvar, varname, context.T.Type == XP.PRIVATE);
                        exp.XNode = memvar;
                        stmts.Add(GenerateExpressionStatement(exp, memvar));
                        ExpressionSyntax initializer = null;
                        if (memvar.Expression != null)
                        {
                            // FoxPro does not have initializers. We support them
                            initializer = memvar.Expression.Get<ExpressionSyntax>();
                        }
                        else if (memvar.T.Type == XP.PUBLIC)
                        {
                            initializer = MakePublicInitializer(memvar.Id.GetText());
                        }
                        if (initializer != null)
                        {
                            exp = GenerateMemVarPut(memvar, varname, initializer);
                            exp.XNode = memvar;
                            stmts.Add(GenerateExpressionStatement(exp, memvar));
                        }
                    }
                    break;

                default:
                    Debug.Assert(false, "Unknown type in Foxmemvardecl", "Type = " + context.T.Text);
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
            context.SetSequencePoint(context.end);
            var stmts = _pool.Allocate<StatementSyntax>();
            foreach (var dimvar in context._DimVars)
            {
                IList<StatementSyntax> dimstmts;
                switch (dimvar.T.Type)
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
                        var varname = GetAmpBasedName(dimvar.Amp, dimvar.Id.Id);
                        var exp = GenerateMemVarDecl(dimvar, varname, false);
                        exp.XNode = dimvar;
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
            context.SetSequencePoint(context.end);
            var stmts = _pool.Allocate<StatementSyntax>();

            // list inside Vars
            if (CurrentEntity?.isScript() == true)
            {
                // Inside scripts we will create local variables for the LPARAMETERS like this
                var prc = (XSharpParserRuleContext)context;
                int p_i = 1;
                foreach (var p in context._LParameters)
                {
                    var name = p.Name.Id.GetText();
                    var type = UsualType;
                    if (p.XT != null && p.XT.Type != null)
                    {
                        type = getDataType(p.XT.Type);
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
            if (dimVar.Id != null)
            {
                var name = CleanVarName(dimVar.Id.GetText());
                MemVarFieldInfo fieldInfo = findVar(name);
                if (dimVar.T.Type == XSharpParser.LOCAL && fieldInfo == null)
                {
                    AddLocalName(name, context);
                }

                if (isDynamic && !_options.HasOption(CompilerOption.MemVars, context, PragmaOptions))
                {
                    var s = GenerateEmptyStatement();
                    s = s.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_DynamicVariablesNotAllowed));
                    s.XNode = dimVar;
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
                        decl.XNode = context;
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
                var arg2 = MakeArgument(dimVar._Dims[0].Get<ExpressionSyntax>());
                if (dimVar._Dims.Count == 2)
                {
                    var arg3 = MakeArgument(dimVar._Dims[1].Get<ExpressionSyntax>());
                    args = MakeArgumentList(arg1, arg2, arg3);
                }
                else
                {
                    args = MakeArgumentList(arg1, arg2);
                }
                mcall = GenerateMethodCall(XSharpQualifiedFunctionNames.FoxRedim, args);
                mcall.XNode = dimVar;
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
                stmt.XNode = dimVar;
                stmts.Add(stmt);
            }
            else
            {
                // something like DIMENSION this.Field(10)
                // needs to be translated to
                // this.Field := __FoxRedim(this.Field,10)
                var expr = dimVar.Expr.Get<ExpressionSyntax>();
                var arg1 = MakeArgument(expr);
                var arg2 = MakeArgument(dimVar._Dims[0].Get<ExpressionSyntax>());
                ArgumentListSyntax args;
                if (dimVar._Dims.Count == 2)
                {
                    var arg3 = MakeArgument(dimVar._Dims[1].Get<ExpressionSyntax>());
                    args = MakeArgumentList(arg1, arg2, arg3);
                }
                else
                {
                    args = MakeArgumentList(arg1, arg2);
                }
                var mcall = GenerateMethodCall(XSharpQualifiedFunctionNames.FoxRedim, args);
                mcall.XNode = dimVar;
                var ass = MakeSimpleAssignment(expr, mcall);
                var stmt = GenerateExpressionStatement(ass, context);
                stmt.XNode = dimVar;
                stmts.Add(stmt);

            }
            return stmts;
        }

        public override void ExitFoxCastExpression([NotNull] XP.FoxCastExpressionContext context)
        {
            // NULL and NOT NULL are accepted for compatibility and only affect SQL casts.
            var type = context.Target?.Get<ExpressionSyntax>() ?? GenerateLiteral(context.Type.Text);
            var args = MakeArgumentList(
                MakeArgument(context.Value.Get<ExpressionSyntax>()),
                MakeArgument(type),
                MakeArgument(context.Width?.Get<ExpressionSyntax>() ?? GenerateLiteral(-1)),
                MakeArgument(context.Decimals?.Get<ExpressionSyntax>() ?? GenerateLiteral(-1)));
            context.Put(GenerateMethodCall(ReservedNames.FoxCast, args));
        }

        public override void ExitMethodCall([NotNull] XP.MethodCallContext context)
        {
            var expr = context.Expr.Get<ExpressionSyntax>();
            if (expr is IdentifierNameSyntax ins)
            {
                var name = ins.Identifier.Text.ToUpperInvariant();
                if (name == XSharpIntrinsicNames.VarType && !context.Start.Text.StartsWith("@@", StringComparison.Ordinal))
                {
                    var args = context.ArgList.Get<ArgumentListSyntax>().Arguments;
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
                    member.XNode = context;     // the binder needs this to recognize DODEFAULT()
                    ArgumentListSyntax argList;
                    if (context.ArgList != null)
                    {
                        argList = context.ArgList.Get<ArgumentListSyntax>();
                    }
                    else
                    {
                        if (entity.Data.HasClipperCallingConvention)
                            argList = MakeArgumentList(MakeArgument(GenerateSimpleName(XSharpSpecialNames.ClipperArgs)));
                        else
                            argList = EmptyArgumentList();
                    }
                    expr = _syntaxFactory.InvocationExpression(member, argList);
                    if (string.Equals(name, "Refresh", StringComparison.OrdinalIgnoreCase) && argList.Arguments.Count == 0 &&
                        (context.Parent is XP.ExpressionStmtContext || context.Parent is XP.FoxexpressionStmtContext))
                    {
                        // The Refresh() of a Form or control has default code, but it also calls the handler of the event, which is this method
                        var lambda = _syntaxFactory.ParenthesizedLambdaExpression(default, default, null, EmptyParameterList(),
                            SyntaxFactory.MakeToken(SyntaxKind.EqualsGreaterThanToken), null, expr);
                        expr = GenerateMethodCall(XSharpSpecialNames.FoxDoDefault, MakeArgumentList(MakeArgument(GenerateSelf()), MakeArgument(lambda)));
                    }
                    context.Put(expr);
                    return;
                }
            }
            // all other method names or syntaxes
            base.ExitMethodCall(context);
            return;
        }
        public override void ExitArrayAccess([NotNull] XP.ArrayAccessContext context)
        {
            // FoxPro allows [] for method calls: oCollection.Remove[1]
            // Here we handle the cases that cannot be an array element: a statement, and an argument by reference.
            // The binder decides about the other cases.
            if (context.Expr.Get<ExpressionSyntax>() is MemberAccessExpressionSyntax member && context.ArgList != null)
            {
                var elements = context.ArgList.Get<BracketedArgumentListSyntax>();
                var items = new ArgumentSyntax[elements.Arguments.Count];
                for (int i = 0; i < items.Length; i++)
                {
                    items[i] = elements.Arguments[i];
                    if (items[i].Expression is PrefixUnaryExpressionSyntax { OperatorToken.Kind: SyntaxKind.AmpersandToken, XNode: XP.PrefixExpressionContext prefix } byRef &&
                        prefix.Op.Type == XP.ADDROF)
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
            base.ExitArrayAccess(context);
        }
        public override void ExitFoxclsvars([NotNull] XP.FoxclsvarsContext context)
        {
            context.SetSequencePoint(context.Member.end);
        }
        public override void ExitFoxclsmethod([NotNull] XP.FoxclsmethodContext context)
        {
            context.SetSequencePoint(context.Member.end);
            context.Put(context.Member.Get<MemberDeclarationSyntax>());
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
            context.SetSequencePoint(context.Member.end);
            context.Put(context.Member.Get<MemberDeclarationSyntax>());
        }

        public override void EnterFoxclass([NotNull] XP.FoxclassContext context)
        {
            ClassEntities.Push(CreateClassEntities());

        }


        public override void ExitFoxaddobject([NotNull] XP.FoxaddobjectContext context)
        {
            context.SetSequencePoint(context.Member.end);
            context.Put(context.Member.Get<MemberDeclarationSyntax>());
        }
        public override void ExitFoxaddobjectclause([NotNull] XP.FoxaddobjectclauseContext context)
        {
            var datatype = context.Type.Get<TypeSyntax>();
            var name = context.Id.GetText();
            var init = createAddObject(context);
            var prop = createProperty(context, name, datatype, context.Modifiers, context.Attributes, init);
            context.Put(prop);
        }

        public ExpressionSyntax createAddObject(XP.FoxaddobjectclauseContext context)
        {
            // The Init event must see the values of the WITH clause. So the runtime sets the values, and waits with the Init event
            // until the object is added to its parent:
            //    (Type) FoxObjectCreator.Create(typeof(Type), {|| Type{} }, "Name", value, ...)
            var type = context.Type.Get<TypeSyntax>();
            var lambda = _syntaxFactory.ParenthesizedLambdaExpression(default, default, null, EmptyParameterList(),
                SyntaxFactory.MakeToken(SyntaxKind.EqualsGreaterThanToken), null, CreateObject(type, EmptyArgumentList()));
            var args = new List<ArgumentSyntax>() { MakeArgument(MakeTypeOf(type)), MakeArgument(lambda) };
            foreach (var field in context._FieldsInits)
            {
                args.Add(MakeArgument(GenerateLiteral(field.Name.GetText())));
                args.Add(MakeArgument(MakeCastTo(UsualType, field.Expr.Get<ExpressionSyntax>())));
            }
            return MakeCastTo(type, GenerateMethodCall(XSharpSpecialNames.FoxAddMember, MakeArgumentList(args.ToArray())));
        }

        public override void ExitFoxclassvars([NotNull] XP.FoxclassvarsContext context)
        {
            context.CsNode = createClassVars(context, null);
        }

        private List<MemberDeclarationSyntax> createClassVars(XP.FoxclassvarsContext context, Dictionary<string, XP.FoxfieldContext> fieldInits)
        {
            var list = new List<MemberDeclarationSyntax>();
            foreach (var varCtx in context._Vars)
            {
                string varName = varCtx.GetText();
                XP.FoxfieldContext fieldInit = null;
                fieldInits?.TryGetValue(varName, out fieldInit);
                var init = fieldInit?.Initializer.Expr.Get<ExpressionSyntax>();
                var varType = getDataType(context.DataType ?? fieldInit?.DataType);
                varType.XCanBeVoStruct = true;
                if (context.Fld != null)
                {
                    var fielddecl = createField(varCtx, varName, varType, context.Modifiers, context.Attributes, init);
                    fielddecl.XNode = context;
                    list.Add(fielddecl);
                }
                else
                {
                    var propdecl = createProperty(varCtx, varName, varType, context.Modifiers, context.Attributes, init);
                    propdecl.XNode = context;
                    list.Add(propdecl);
                }
            }
            return list;
        }

        public override void EnterFoxmethod([NotNull] XP.FoxmethodContext context)
        {
            Check4ClipperCC(context, context.Sig.ParamList?._Params, context.Sig.CallingConvention?.Convention, context.Sig.Type);
            var name = context.Id.GetText().ToUpperInvariant();
            if (name == "INIT" && (context.Params == null || context.Params._Params.Count == 0))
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
            CheckVirtualOverride(context, context.Modifiers?._Tokens);
        }

        public override void ExitFoxmethod([NotNull] XP.FoxmethodContext context)
        {
            context.SetSequencePoint(context.T.Token, context.end.Stop);
            var idName = context.Id.Get<SyntaxToken>();
            var mods = context.Modifiers?.GetList<SyntaxToken>() ?? DefaultMethodModifiers(context, context.TypeParameters != null);
            var isExtern = mods.Any((int)SyntaxKind.ExternKeyword);
            var isAbstract = mods.Any((int)SyntaxKind.AbstractKeyword);
            var isStatic = mods.Any((int)SyntaxKind.StaticKeyword);
            var hasNoBody = isExtern || isAbstract || context.Sig.ExpressionBody != null;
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
            var attributes = getAttributes(context.Attributes);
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
            var parameters = getParameters(context.ParamList);
            var body = hasNoBody ? null : processEntityBody(context);
            var expressionBody = GetExpressionBody(context.Sig.ExpressionBody);
            var returntype = context.ReturnType?.Get<TypeSyntax>();
            if (returntype == null)
            {
                if (context.RealType == XP.ASSIGN)
                {
                    returntype = VoidType;
                }
                else  // method and access
                {
                    returntype = _getMissingType();
                    returntype.XNode = context;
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
                context.StmtBlk.Put(body);
            }
            if (context.RealType == XP.ASSIGN)
            {
                // Assign does not need a return.
                // So do not add missing returns
                returntype = VoidType;
            }
            else if (context.StmtBlk != null && !hasNoBody)
            {
                body = AddMissingReturnStatement(body, context.StmtBlk, returntype, warning: context.T.Token.Type != XP.PROCEDURE);
            }
            MemberDeclarationSyntax m = _syntaxFactory.MethodDeclaration(
                attributeLists: attributes,
                modifiers: mods,
                returnType: returntype,
                explicitInterfaceSpecifier: null,
                identifier: idName,
                typeParameterList: getTypeParameters(context.TypeParameters),
                parameterList: parameters,
                constraintClauses: getTypeConstraints(context._ConstraintsClauses),
                body: body,
                expressionBody: expressionBody,
                semicolonToken: (!hasNoBody && context.StmtBlk != null) ? null : SyntaxFactory.SemicolonToken);
            if (hasExtensionAttribute)
            {
                m = m.WithAdditionalDiagnostics(new SyntaxDiagnosticInfo(ErrorCode.ERR_ExplicitExtension));
            }
            bool separateMethod = false;
            context.Put(m);
            if (context.Data.IsProperty && !separateMethod)
            {
                if (context.Data.HasClipperCallingConvention && context.CC != null)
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
            var mods = context.Modifiers?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility();
            context.TypeData.Partial = mods.Any((int)SyntaxKind.PartialKeyword);
            var baseTypes = _pool.AllocateSeparated<BaseTypeSyntax>();
            var baseType = context.BaseType?.Get<TypeSyntax>();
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
            foreach (var mCtx in context._Members)
            {
                if (mCtx is XP.FoxclsfieldContext cfi)
                {
                    fieldInits[cfi.Member.Initializer.Name.GetText()] = cfi.Member;
                }
            }
            // Collect list of FieldNames from clsvarscontext to prevent generating properties twice
            foreach (var mCtx in context._Members)
            {
                if (mCtx is XP.FoxclsvarsContext fcfc)
                {
                    var mem = fcfc.Member;
                    foreach (var v in mem._Vars)
                    {
                        fieldNames.Add(v.GetText().ToLowerInvariant());
                    }
                    if (fieldInits.Count > 0)
                    {
                        mem.CsNode = createClassVars(mem, fieldInits);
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
            foreach (var mCtx in context._Members)
            {
                if (mCtx is XP.FoxclsfieldContext cfi)
                {
                    var fld = cfi.Member.Initializer.Name.GetText();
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
                    var clause = fic.Member;
                    var type = clause.Type.Get<TypeSyntax>();
                    if (baseTypes.Count > 0)
                        baseTypes.AddSeparator(SyntaxFactory.CommaToken);
                    baseTypes.Add(_syntaxFactory.SimpleBaseType(type));

                }
                else if (mCtx is XP.FoxclsmethodContext cmc)
                {
                    if (cmc.Member.CsNode is MemberDeclarationSyntax mds)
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
                attributeLists: getAttributes(context.Attributes),
                modifiers: mods,
                keyword: SyntaxFactory.MakeToken(SyntaxKind.ClassKeyword),
                identifier: context.Id.Get<SyntaxToken>(),
                typeParameterList: getTypeParameters(context.TypeParameters),
                parameterList: null, //TODO nvk
                baseList: _syntaxFactory.BaseList(SyntaxFactory.ColonToken, baseTypes),
                constraintClauses: getTypeConstraints(context._ConstraintsClauses),
                openBraceToken: SyntaxFactory.OpenBraceToken,
                members: members,
                closeBraceToken: SyntaxFactory.CloseBraceToken,
                semicolonToken: null);
            _pool.Free(members);
            _pool.Free(baseTypes);
            if (context.Namespace != null)
            {
                m = AddNameSpaceToMember(context.Namespace, m);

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
            if (context.BaseType == null || context.TypeData.Partial)
                return null;
            // Only properties with a visibility that can be combined with the inherited property
            static bool canInherit(XP.AttributesContext attributes, XP.ClassvarModifiersContext modifiers, LanguageService.SyntaxTree.IToken fld)
            {
                if (attributes != null || fld != null)
                    return false;
                if (modifiers != null)
                {
                    foreach (var token in modifiers._Tokens)
                    {
                        if (token.Type != XP.PROTECTED && token.Type != XP.PUBLIC && token.Type != XP.EXPORT)
                            return false;
                    }
                }
                return true;
            }
            var names = context.InheritableProperties;
            var excluded = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
            foreach (var member in context._Members)
            {
                if (member is XP.FoxclsvarsContext vars)
                {
                    var ok = canInherit(vars.Member.Attributes, vars.Member.Modifiers, vars.Member.Fld);
                    foreach (var v in vars.Member._Vars)
                    {
                        (ok ? names : excluded).Add(v.GetText());
                    }
                }
                else if (member is XP.FoxclsfieldContext field)
                {
                    var ok = canInherit(field.Member.Attributes, field.Member.Modifiers, field.Member.Fld);
                    (ok ? names : excluded).Add(field.Member.Initializer.Name.GetText());
                }
                else if (member is XP.FoxclsmethodContext method)
                {
                    var name = method.Member.Id.GetText();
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
            foreach (var member in context._Members)
            {
                if (member is XP.FoxclsfieldContext field)
                {
                    var name = field.Member.Initializer.Name.GetText();
                    // The last value is used when there is more than one
                    if (names.Contains(name) && fieldInits[name] == field.Member)
                    {
                        var assign = MakeSimpleAssignment(MakeSimpleMemberAccess(GenerateSelf(), GenerateSimpleName(name)),
                            field.Member.Initializer.Expr.Get<ExpressionSyntax>());
                        var stmt = _syntaxFactory.ExpressionStatement(attributeLists: default, assign, SyntaxFactory.SemicolonToken);
                        stmt.XNode = field;
                        stmts.Add(stmt);
                    }
                }
            }
            // The objects are added after the properties have their values. The binder uses these calls only for a Custom
            foreach (var member in context._Members)
            {
                if (member is XP.FoxaddobjectContext added)
                    stmts.Add(createAddObjectCall(added));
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
            fdecl.XNode = context;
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
            getAccessor.XNode = context;
            getAccessor.XGenerated = true;
            accessors.Add(getAccessor);
            var setAccessor = _syntaxFactory.AccessorDeclaration(SyntaxKind.SetAccessorDeclaration,
                    default, default,
                    SyntaxFactory.MakeToken(SyntaxKind.SetKeyword),
                    null,
                    null,
                    SyntaxFactory.SemicolonToken);
            setAccessor.XNode = context;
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
            prop.XNode = context;
            return prop;
        }

        public override void ExitFoxfield([NotNull] XP.FoxfieldContext context)
        {
            TypeSyntax dt = getDataType(context.DataType);
            string fieldName = context.Initializer.Name.GetText();
            var init = context.Initializer.Expr.Get<ExpressionSyntax>();
            if (context.Fld != null)
            {
                var flddecl = createField(context, fieldName, dt, context.Modifiers, context.Attributes, init);
                if (flddecl != null)
                {
                    context.Put(flddecl);
                }
            }
            else
            {
                var propdecl = createProperty(context, fieldName, dt, context.Modifiers, context.Attributes, init);
                if (propdecl != null)
                {
                    context.Put(propdecl);
                }
            }
        }

        // SELF:__FoxAddObject("Name", SELF:Name)
        private StatementSyntax createAddObjectCall(XP.FoxaddobjectContext context)
        {
            var addobject = context.Member;
            var name = addobject.Id.GetText();
            var prop = MakeSimpleMemberAccess(GenerateSelf(), GenerateSimpleName(name));
            var mcall = GenerateThisMethodCall(XSharpSpecialNames.FoxAddObject,
                MakeArgumentList(MakeArgument(GenerateLiteral(name)), MakeArgument(prop)));
            var stmt = GenerateExpressionStatement(mcall, context, true);
            stmt.XNode = addobject;
            return stmt;
        }

        private ConstructorDeclarationSyntax createConstructor(XP.FoxclassContext context, SyntaxListBuilder<MemberDeclarationSyntax> members,
            List<string> fieldNames, ConstructorDeclarationSyntax existingctor)
        {
            var stmts = new List<StatementSyntax>();
            var attributeLists = _pool.Allocate<AttributeListSyntax>();

            ParameterListSyntax initparams = EmptyParameterList();
            ConstructorDeclarationSyntax ctor = null;
            bool hasInit = false;
            foreach (var member in context._Members)
            {
                if (member is XP.FoxclsmethodContext fm)
                {
                    // fetch parameters from procedure/function init, so they can be copied to the generated constructor
                    var method = fm.Member;
                    if (string.Equals(method.Id.GetText(), "init", StringComparison.OrdinalIgnoreCase))
                    {
                        var syntax = method.Get<MethodDeclarationSyntax>();
                        initparams = syntax.ParameterList;
                        attributeLists.AddRange(syntax.AttributeLists);
                        hasInit = true;
                    }
                }
                else if (member is XP.FoxaddobjectContext fac)
                {
                    stmts.Add(createAddObjectCall(fac));
                }
            }
            // The generated calls for a Form or control. The binder leaves these out for a class that inherits from Custom
            void addCreateCalls(params ArgumentSyntax[] initArgs)
            {
                if (context.TypeParameters != null)
                    return;
                var begin = GenerateExpressionStatement(GenerateThisMethodCall(XSharpSpecialNames.FoxBeginCreate, EmptyArgumentList()), context, true);
                begin.XGenerated = true;
                stmts.Insert(0, begin);
                var endArgs = new List<ArgumentSyntax>() { MakeArgument(MakeTypeOf(GenerateSimpleName(context.Id.GetText()))) };
                endArgs.AddRange(initArgs);
                var end = GenerateExpressionStatement(GenerateThisMethodCall(XSharpSpecialNames.FoxEndCreate, MakeArgumentList(endArgs.ToArray())), context, true);
                end.XGenerated = true;
                stmts.Add(end);
            }
            if (hasInit || existingctor != null)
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
                    addCreateCalls();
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
                    var id = context.Id.Get<SyntaxToken>();
                    GenerateAttributeList(attributeLists, SystemQualifiedNames.CompilerGenerated);
                    addCreateCalls(argList.ToArray());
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
                var id = context.Id.Get<SyntaxToken>();
                GenerateAttributeList(attributeLists, SystemQualifiedNames.CompilerGenerated);
                attributeLists.Add(MakeClipperCallingConventionAttribute(new List<ExpressionSyntax>()));
                addCreateCalls(arg);
                var body = MakeBlock(stmts);
                ctor = _syntaxFactory.ConstructorDeclaration(attributeLists, mods, id, pars, chain, body, null, null);
                ctor.XGenerated = true;
            }
            _pool.Free(attributeLists);
            return ctor;
        }
        public override void EnterFoxdll([NotNull] XP.FoxdllContext context)
        {
            if (context._Params?.Count > 0)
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

            var attributeList = getAttributes(context.Attributes);
            TypeSyntax type = foxdllGetType(context.Type);  // handle integer, single, double etc.
            SyntaxList<SyntaxToken> modifiers = default;

            if (context.Address != null)
            {
                SyntaxListBuilder list = _pool.Allocate();
                list.Add(SyntaxFactory.MakeToken(SyntaxKind.RefKeyword, context.Address.Text));
                modifiers = list.ToList();
                _pool.Free(list);
            }
            var foxdll = context.Parent as XP.FoxdllContext;
            var pos = foxdll._Params.IndexOf(context) + 1;
            SyntaxToken id;
            if (context.Name != null)
                id = context.Name.Get<SyntaxToken>();
            else
                id = SyntaxFactory.MakeIdentifier("$param" + pos.ToString());

            var par = _syntaxFactory.Parameter(
                attributeLists: attributeList,
                modifiers: modifiers,
                type: type,
                identifier: id,
                @default: null);

            if (type == StringType && context.Address != null)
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
            string dllName = context.Dll.GetText();
            if (context.Extension != null)
            {
                dllName += "." + context.Extension.GetText();
            }

            ExpressionSyntax dllExpr = GenerateLiteral(dllName);
            SyntaxToken id = context.Id.Get<SyntaxToken>();
            ExpressionSyntax entrypoint = null;
            // When the AS Alias=identifier clause is used then we want to use that as the Id of the function.
            if (context.Alias != null)
            {
                id = context.Alias.Get<SyntaxToken>();
                entrypoint = GenerateLiteral(context.Id.GetText());
            }
            var returnType = foxdllGetType(context.Type);// handle integer, single, double etc.

            ParameterListSyntax parameters;
            if (context._Params.Count > 0)
            {
                var @params = _pool.AllocateSeparated<ParameterSyntax>();
                foreach (var paramCtx in context._Params)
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
            var modifiers = context.Modifiers?.GetList<SyntaxToken>() ?? TokenListWithDefaultVisibility(false, SyntaxKind.StaticKeyword, SyntaxKind.ExternKeyword);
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
            var sourceText = context.String.Text;
            var arg2 = GenerateLiteral(context.B.Type != XP.BACKBACKSLASH);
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
