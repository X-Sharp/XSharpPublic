//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#if !VSPARSER
#nullable disable
using System.Collections.Generic;
using Antlr4.Runtime;

namespace LanguageService.CodeAnalysis.XSharp.SyntaxParser
{
    /// <summary>
    /// The answers of the ANTLR contexts to <see cref="IXNodeFacts"/>: the code the downstream sites used before, moved here
    /// unchanged in meaning.
    /// </summary>
    public partial class XSharpParserRuleContext : IXNodeFacts
    {
        // ---------------------------------------------------------------- position

        IToken IXNodeFacts.FirstToken => Start;

        // was CSharpSyntaxTree.GetXNodeSpan
        IXNodeFacts IXNodeFacts.SequencePointNode
        {
            get
            {
                var xNode = this;
                if (xNode is not XSharpParser.StatementContext)
                {
                    switch (xNode.Parent)
                    {
                        case XSharpParser.CommonLocalDeclContext:
                        case XSharpParser.VarLocalDeclContext:
                        case XSharpParser.MemvardeclContext:
                        case XSharpParser.FoxmemvardeclContext:
                        case XSharpParser.FoxlparametersContext:
                        case XSharpParser.FilewidevarContext:

                        case XSharpParser.ClassvarsContext:
                        case XSharpParser.VoglobalContext:
                        case XSharpParser.XppclassvarsContext:
                        case XSharpParser.FoxclassvarsContext:
                            // We want to set the error on the variable and not the statement
                            break;
                        case XSharpParser.CaseStmtContext:
                        case XSharpParser.IfStmtContext:
                            // sequence point on the block condition
                            // do not set the breakpoint on the top level
                            break;
                        case XSharpParser.IMultiElementContext:
                        case XSharpParser.AccessMemberContext:
                        case XSharpParser.AssignmentExpressionContext:
                        case XSharpParser.BinaryExpressionContext:
                        case XSharpParser.MethodCallContext:
                        case XSharpParser.CtorCallContext:
                        case XSharpParser.DelegateCtorCallContext:
                        case XSharpParser.GlobalAttributesContext:
                        case XSharpParser.StatementBlockContext:
                        case XSharpParser.StatementContext:
                        case XSharpParser.ClassmemberContext:
                        case XSharpParser.IifContext:
                        case XSharpParser.LinqQueryContext:
                            xNode = (XSharpParserRuleContext)xNode.Parent;
                            break;
                    }
                }
                return xNode;
            }
        }

        // was Binder_Expressions
        string IXNodeFacts.SourceText => GetText();

        // was CSharpSyntaxTree
        bool IXNodeFacts.IsScript => this is XSharpParser.ScriptContext;

        // was XSharpParserRuleContext.GetLeadingTrivia
        bool IXNodeFacts.IsDefine => this is XSharpParser.VodefineContext;

        // GetLeadingTrivia and GetFunctionDoc are the public methods in XSharpParserRuleContext.cs

        // ---------------------------------------------------------------- member info

        // was the GetEntity helpers
        MemberData IXNodeFacts.EntityMemberData
        {
            get
            {
                if (this is XSharpParser.IMemberContext ent)
                    return ent.Data;
                if (GetChild(0) is XSharpParser.IMemberContext entchild)
                    return entchild.Data;
                return null;
            }
        }

        // was MethodCompiler
        MemberData IXNodeFacts.DeclaredMemberData
        {
            get
            {
                XSharpParserRuleContext xnode = this;
                if (xnode is XSharpParser.ClsmethodContext cmc)
                {
                    xnode = cmc.Member;
                }
                else if (xnode is XSharpParser.FoxclsmethodContext fmc)
                {
                    xnode = fmc.Member;
                }
                return (xnode as XSharpParser.IMemberContext)?.Data;
            }
        }

        // was MemberSymbolExtensions.HasClipperCallingConvention
        bool? IXNodeFacts.HasClipperCallingConvention
        {
            get
            {
                IXParseTree xnode = this;
                if (xnode is XSharpParser.ClsmethodContext clsmethod)
                {
                    xnode = clsmethod.Member;
                }
                if (xnode is XSharpParser.IMemberContext member)
                {
                    return member.Data.HasClipperCallingConvention;
                }
                if (xnode is XSharpParser.IXPPMemberContext xmember)
                {
                    return xmember.Data.HasClipperCallingConvention;
                }
                return null;
            }
        }

        // was DocumentationCommentIDVisitor.PartVisitor
        MemberData IXNodeFacts.OwnMemberData => (this as XSharpParser.IMemberContext)?.Data;

        // was DocumentationCommentIDVisitor.PartVisitor
        int IXNodeFacts.DeclaredParameterCount => (this as XSharpParser.IMemberContext)?.Params._Params.Count ?? 0;

        // was Binder_Expressions: GetCurrentMember starts at the parent
        MemberData IXNodeFacts.EnclosingMemberData => this.GetCurrentMember()?.Data;

        // was Binder_Expressions: the walk starts at the node itself
        void IXNodeFacts.MarkEnclosingMemberHasUndeclared()
        {
            var parent = this;
            while (parent != null)
            {
                if (parent is XSharpParser.IMemberContext)
                    break;
                parent = parent.Parent as XSharpParserRuleContext;
            }
            if (parent is XSharpParser.IMemberContext iec)
            {
                iec.Data.HasUndeclared = true;
            }
        }

        // was MethodCompiler.CheckFoxProClass
        bool IXNodeFacts.IsFoxDefineClass => GetChild(0) is XSharpParser.FoxclassContext;

        HashSet<string> IXNodeFacts.FoxInheritableProperties =>
            (this as XSharpParser.FoxclassContext ?? GetChild(0) as XSharpParser.FoxclassContext)?.InheritableProperties;

        bool IXNodeFacts.IsFoxClassField => this is XSharpParser.FoxclsfieldContext;

        // ---------------------------------------------------------------- member access, calls, arguments

        // was DiagnosticsPass, LocalRewriter_Latebound
        bool IXNodeFacts.IsMemberAccess => this is XSharpParser.AccessMemberContext;

        // was DiagnosticsPass.XsCheckMemberAccess, Binder_Expressions
        IToken IXNodeFacts.MemberAccessOperator => (this as XSharpParser.AccessMemberContext)?.Op;

        // was DiagnosticsPass.XsCheckMemberAccess
        string IXNodeFacts.MemberAccessNameText => ((XSharpParser.AccessMemberContext)this).Name.GetText();

        // was Binder_Expressions.MustBeInstanceMemberAccess
        IToken IXNodeFacts.MemberAccessOperatorThroughArrayElement
        {
            get
            {
                XSharpParserRuleContext xnode = this;
                if (xnode is XSharpParser.ArrayElementContext aec)
                {
                    xnode = aec.Expr;
                }
                return (xnode as XSharpParser.AccessMemberContext)?.Op;
            }
        }

        // was DiagnosticsPass.GenerateColonWarning
        string IXNodeFacts.TypeOrNamespaceText =>
            this is XSharpParser.AccessMemberContext || this is XSharpParser.DatatypeContext ? GetText() : null;

        // was DiagnosticsPass.XsVisitCall
        IXNodeFacts IXNodeFacts.InvokedExpression => (this as XSharpParser.MethodCallContext)?.Expr;

        // was Binder_Invocation
        string IXNodeFacts.InvokedExpressionText => (this as XSharpParser.MethodCallContext)?.Expr.GetText();

        // was DiagnosticsPass.XsVisitEventAssignmentOperator
        IXNodeFacts IXNodeFacts.AssignmentLeft => (this as XSharpParser.AssignmentExpressionContext)?.Left;

        // was LocalRewriter_Conversion
        IXNodeFacts IXNodeFacts.AssignmentRight => (this as XSharpParser.AssignmentExpressionContext)?.Right;

        // was DiagnosticsPass.XsVisitCall, LocalRewriter_ClipperCall
        bool IXNodeFacts.IsCall => this is XSharpParser.ICallContext;

        // was LocalRewriter_ClipperCall
        bool IXNodeFacts.CallHasRefArguments => this is XSharpParser.ICallContext icall && icall.HasRefArguments;

        // was LocalRewriter_Latebound
        bool IXNodeFacts.MethodCallHasRefArguments => this is XSharpParser.MethodCallContext or XSharpParser.ArrayAccessContext && ((XSharpParser.ICallContext)this).HasRefArguments;

        // was LocalRewriter_ClipperCall.VisitCtorCallClipperConvention
        bool IXNodeFacts.PrimaryCtorCallHasRefArguments =>
            (this as XSharpParser.PrimaryExpressionContext)?.Expr is XSharpParser.CtorCallContext ctor && ctor.HasRefArguments;

        // was DiagnosticsPass.XsVisitCall
        bool IXNodeFacts.IsNamedArgument => this is XSharpParser.NamedArgumentContext;

        // was DiagnosticsPass.XsVisitCall
        IToken IXNodeFacts.ArgumentRefOutToken => (this as XSharpParser.NamedArgumentContext)?.RefOut;

        // ---------------------------------------------------------------- FoxPro member access

        // was LocalRewriter_Latebound, LocalRewriter_ClipperCall, Binder_Expressions
        bool IXNodeFacts.IsFoxMemberAccess => this is XSharpParser.AccessMemberContext amc && amc.IsFox;

        // was Binder_Expressions
        bool IXNodeFacts.IsDotExpression => this is XSharpParser.AccessMemberContext amc && amc.IsDotExpression;

        // was Binder_Expressions
        bool IXNodeFacts.HasMPrefix => this is XSharpParser.AccessMemberContext amc && amc.HasMPrefix;

        // was LocalRewriter_Latebound, LocalRewriter_ClipperCall
        string IXNodeFacts.FoxAreaName => ((XSharpParser.AccessMemberContext)this).AreaName;

        // was LocalRewriter_ClipperCall, Binder_Expressions
        string IXNodeFacts.FoxFieldName => ((XSharpParser.AccessMemberContext)this).FieldName;

        // was LocalRewriter_Latebound
        bool IXNodeFacts.HasThisReference => ((XSharpParser.AccessMemberContext)this).HasThisReference;

        // was LocalRewriter_Latebound
        bool IXNodeFacts.FoxReceiverIsSimpleName =>
            ((XSharpParser.AccessMemberContext)this).Expr is XSharpParser.PrimaryExpressionContext pc && pc.Expr is XSharpParser.NameExpressionContext;

        // was Binder_Expressions
        IXNodeFacts IXNodeFacts.SelfOrParentMemberAccess
        {
            get
            {
                XSharpParserRuleContext xnode = this;
                if (xnode is not XSharpParser.AccessMemberContext)
                {
                    xnode = xnode.Parent as XSharpParserRuleContext;
                }
                return xnode as XSharpParser.AccessMemberContext;
            }
        }

        // ---------------------------------------------------------------- casts

        // was Binder_Expressions, OverloadResolution.IsVoCast/IsVoConvert
        XCastForm IXNodeFacts.CastForm
        {
            get
            {
                if (this.IsVoCast())
                    return XCastForm.VoCast;
                if (this.IsVoConvert())
                    return XCastForm.VoConversion;
                return XCastForm.None;
            }
        }

        // was OverloadResolution.IsCastClass
        bool IXNodeFacts.IsCastClass => this.IsCastClass();

        // was Conversions
        XCastForm IXNodeFacts.EnclosingCastForm
        {
            get
            {
                bool voCast = false;
                bool voConvert = false;
                XSharpParserRuleContext xNode = this;
                if (xNode is XSharpParser.PrimaryExpressionContext pex)
                    xNode = pex.Expr;
                while (xNode != null)
                {
                    if (xNode is XSharpParser.AssignmentExpressionContext)
                        break;
                    // voCast = type(_CAST, expr )
                    voCast = xNode is XSharpParser.VoCastExpressionContext;
                    if (voCast)
                        break;
                    // voConvert = type( expr )
                    voConvert = xNode is XSharpParser.VoConversionExpressionContext;
                    if (voConvert)
                        break;
                    // typeCast = (type) expr
                    xNode = xNode.XParent;
                    if (xNode is XSharpParser.StatementContext)
                        break;
                }
                return voCast ? XCastForm.VoCast : voConvert ? XCastForm.VoConversion : XCastForm.None;
            }
        }

        // was XSharpSyntaxTree.XIsExplicitTypeCastInCode
        bool IXNodeFacts.ContainsCast => ContainsCast;

        // ---------------------------------------------------------------- literals and operators

        // was Conversions, Binder_Statements
        bool IXNodeFacts.IsNullPtrLiteral => this.IsNullPtr();

        // was XSharpSyntaxTree.XIsNil: the child count excludes a binary expression such as NIL != 10
        bool IXNodeFacts.IsNilLiteral => ChildCount == 1 && Start?.Type == XSharpLexer.NIL;

        // was Binder_Operators.IsNullNode
        IToken IXNodeFacts.LiteralToken
        {
            get
            {
                var xnode = this as XSharpParser.LiteralExpressionContext;
                if (xnode == null && this is XSharpParser.PrimaryExpressionContext pexp)
                {
                    xnode = pexp.Expr as XSharpParser.LiteralExpressionContext;
                }
                return xnode?.Literal.Token;
            }
        }

        // was Binder_Operators
        IToken IXNodeFacts.PrimaryFirstToken => (this as XSharpParser.PrimaryExpressionContext)?.Start;

        // was Binder_Operators
        bool IXNodeFacts.IsAliasedPrimary =>
            this is XSharpParser.PrimaryExpressionContext pec && pec.Expr is XSharpParser.AliasedExpressionContext;

        // was Binder_Statements
        IToken IXNodeFacts.BinaryOperator => (this as XSharpParser.BinaryExpressionContext)?.Op;

        // was Binder_Operators
        IXNodeFacts IXNodeFacts.BinaryExpressionInCodeblock
        {
            get
            {
                if (this is XSharpParser.CodeblockCodeContext cbc)
                    return cbc.Expr as XSharpParser.BinaryExpressionContext;
                return this as XSharpParser.BinaryExpressionContext;
            }
        }

        // was Binder_Operators
        IXNodeFacts IXNodeFacts.BinaryExpressionThroughWrappers
        {
            get
            {
                XSharpParser.BinaryExpressionContext xnode = null;
                if (this is XSharpParser.BinaryExpressionContext)
                {
                    xnode = this as XSharpParser.BinaryExpressionContext;
                }
                else if (this is XSharpParser.CodeblockCodeContext)
                {
                    var cbc = this as XSharpParser.CodeblockCodeContext;
                    if (cbc.Expr is XSharpParser.BinaryExpressionContext)
                        xnode = cbc.Expr as XSharpParser.BinaryExpressionContext;
                }
                if (this is XSharpParser.ArrayElementContext actx)
                {
                    xnode = actx.Expr as XSharpParser.BinaryExpressionContext;
                }
                return xnode;
            }
        }

        // was Binder_Statements
        IToken IXNodeFacts.AssignmentOperator => (this as XSharpParser.AssignmentExpressionContext)?.Op;

        // was Binder_Operators
        bool IXNodeFacts.IsDefineInitializer => Parent is XSharpParser.VodefineContext;

        // ---------------------------------------------------------------- argument context

        // was DiagnosticsPass
        bool IXNodeFacts.IsDirectArgument =>
            Parent is XSharpParser.NamedArgumentContext || Parent is XSharpParser.UnnamedArgumentContext;

        // was DiagnosticsPass
        bool IXNodeFacts.IsDirectArgumentOrAssignmentOperand =>
            Parent is XSharpParser.NamedArgumentContext || Parent is XSharpParser.UnnamedArgumentContext ||
            Parent is XSharpParser.AssignmentExpressionContext;

        // was OverloadResolution
        bool IXNodeFacts.ParentIsQoutStatement => Parent is XSharpParser.QoutStmtContext;

        // was XSharpSyntaxTree.XIsMissingArgument
        bool IXNodeFacts.IsMissingArgument
        {
            get
            {
                if (this is XSharpParser.NamedArgumentContext nac)
                    return nac.IsMissing;
                if (this is XSharpParser.UnnamedArgumentContext uac)
                    return uac.IsMissing;
                return false;
            }
        }

        // was XSharpSyntaxTree.XIsCodeBlock
        bool IXNodeFacts.IsRealCodeBlock => this.IsRealCodeBlock();

        // was XSharpSyntaxTree.XCodeBlockSource
        string IXNodeFacts.CodeBlockSource => this.CodeBlockSource();

        // ---------------------------------------------------------------- declarations

        // was Binder_Operators, LocalRewriter_ClipperCall
        bool IXNodeFacts.IsLocalVariableDeclaration => this is XSharpParser.LocalvarContext;

        // was LocalRewriter_ClipperCall, ConstantValueUtils
        bool IXNodeFacts.IsClassVarDeclaration => this is XSharpParser.ClassvarContext;

        // was LocalRewriter_ClipperCall
        bool IXNodeFacts.IsStructMemberDeclaration => this is XSharpParser.VostructmemberContext;

        // was Binder_Operators, LocalRewriter_ClipperCall
        IToken IXNodeFacts.DeclarationAsToken
        {
            get
            {
                if (this is XSharpParser.LocalvarContext lvc)
                    return lvc.As;
                if (this is XSharpParser.ClassvarContext cvc)
                    return cvc.As;
                if (this is XSharpParser.VostructmemberContext vmc)
                    return vmc.As;
                return null;
            }
        }

        // was Binder_Invocation.GetTypedPtrName
        string IXNodeFacts.TypedPointerTypeName
        {
            get
            {
                // GLobals and Instance variables are all of type ClassvarContext
                if (this is XSharpParser.ClassvarContext cvc)
                {
                    var pdtc = cvc.DataType as XSharpParser.PtrDatatypeContext;
                    if (pdtc != null)
                        return pdtc.TypeName.GetText();

                }
                // Locals are of type LocalVarContext
                else if (this is XSharpParser.LocalvarContext lvc)
                {
                    var pdtc = lvc.DataType as XSharpParser.PtrDatatypeContext;
                    if (pdtc != null)
                        return pdtc.TypeName.GetText();
                }
                else if (this is XSharpParser.VostructmemberContext smc)
                {
                    var pdtc = smc.DataType as XSharpParser.PtrDatatypeContext;
                    if (pdtc != null)
                        return pdtc.TypeName.GetText();

                }
                return null;
            }
        }

        // was SourceMemberFieldSymbol.GetVOGlobalType
        bool IXNodeFacts.IsNamedTypedPointer
        {
            get
            {
                XSharpParser.DatatypeContext dt = null;
                if (this is XSharpParser.ClassvarContext cvc)
                {
                    dt = cvc.DataType;
                }
                if (this is XSharpParser.VostructmemberContext smc)
                {
                    dt = smc.DataType;
                }
                if (this is XSharpParser.LocalvarContext lvc)
                {
                    dt = lvc.DataType;
                }
                return dt is XSharpParser.PtrDatatypeContext ptrdtc && ptrdtc.TypeName.Name != null;
            }
        }

        // was SourceMemberFieldSymbol.GetVOGlobalType
        string IXNodeFacts.DefineName => ((XSharpParser.VodefineContext)this).Id.GetText();

        // was SourceMemberFieldSymbol.GetVOGlobalType
        bool IXNodeFacts.DefineHasType => ((XSharpParser.VodefineContext)this).DataType != null;

        // was Binder_Statements
        bool IXNodeFacts.IsFoxDimensionVariable => this is XSharpParser.FoxdimvarContext;

        // was SourcePropertySymbolBase
        bool IXNodeFacts.IsMethodDeclaration => this is XSharpParser.MethodContext;
    }

    // moved from OverloadResolution.cs: the transformation uses IsVoCast as well
    internal static class CastExtensionMethods
    {
        internal static bool IsVoCast(this XSharpParserRuleContext node)
        {
            if (node is XSharpParser.PrimaryExpressionContext pec)
            {
                return pec.Expr is XSharpParser.VoCastExpressionContext;
            }
            return false;
        }
        internal static bool IsVoConvert(this XSharpParserRuleContext node)
        {
            if (node is XSharpParser.PrimaryExpressionContext pec)
            {
                return pec.Expr is XSharpParser.VoConversionExpressionContext;
            }
            return false;
        }
        internal static bool IsCastClass(this XSharpParserRuleContext node)
        {
            return node != null && node.Start?.Type == XSharpLexer.CASTCLASS;
        }
    }
}
#endif
