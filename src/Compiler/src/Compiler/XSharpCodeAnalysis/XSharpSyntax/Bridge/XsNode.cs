//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable
using System;
using Antlr4.Runtime;
using Antlr4.Runtime.Misc;
using Antlr4.Runtime.Tree;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis;

namespace XSharp.Syntax.Bridge
{
    /// <summary>
    /// The side object of a bridged context: one per context that has an <see cref="XsOrigin"/>, also when two contexts are built
    /// from one node (keyed like <see cref="XsLowerTable"/>: node, stream ordinal and role). It is to take the context's place
    /// as the source of the C# nodes the tree transformation generates; for now every answer comes from <see cref="Context"/>.
    /// </summary>
    internal sealed class XsNode : IXNodeFacts
    {
        internal XsNode(XsOrigin origin, XsRole role, XSharpParserRuleContext context)
        {
            Origin = origin;
            Role = role;
            Context = context;
        }

        /// <summary>The node and stream ordinal the context was built from.</summary>
        internal XsOrigin Origin { get; }

        /// <summary>Which of the node's contexts this is; set when the bridge registers the context with another role.</summary>
        internal XsRole Role { get; set; }

        /// <summary>The context this side object belongs to.</summary>
        internal XSharpParserRuleContext Context { get; }

        private IXNodeFacts Facts => Context;

        // ---------------------------------------------------------------- tree answers

        /// <summary>The answer of a <c>Tree*</c> method for a fact that is not read from the new tree yet: the context answers it.</summary>
        private static readonly object Unanswered = new object();

        /// <summary>
        /// Test hook: called with the fact's name before its tree answer is used; a non-null result replaces the tree answer (a
        /// planted difference for the facts check). Null outside the tests.
        /// </summary>
        internal static Func<string, XsNode, object> TestOverride;

        /// <summary>
        /// The parameterless facts (<see cref="IXNodeFacts"/> and <see cref="IXParseTree"/>, without the <c>CsNode</c> state): name, the
        /// answer of a context and the answer of the new tree (<see cref="Unanswered"/> when not ported). Read by <see cref="XsFactsCheck"/>.
        /// </summary>
        internal static readonly (string Name, Func<IXNodeFacts, object> Context, Func<XsNode, object> Tree)[] FactTable =
        {
            (nameof(IXParseTree.Position), f => f.Position, n => n.TreePosition()),
            (nameof(IXParseTree.FullWidth), f => f.FullWidth, n => n.TreeFullWidth()),
            (nameof(IXParseTree.SourceFileName), f => f.SourceFileName, n => n.TreeSourceFileName()),
            (nameof(IXParseTree.Line), f => f.Line, n => n.TreeLine()),
            (nameof(IXParseTree.Column), f => f.Column, n => n.TreeColumn()),
            (nameof(IXParseTree.SourceSymbol), f => f.SourceSymbol, n => n.TreeSourceSymbol()),
            (nameof(IXNodeFacts.FirstToken), f => f.FirstToken, n => n.TreeFirstToken()),
            (nameof(IXNodeFacts.SequencePointNode), f => f.SequencePointNode, n => n.TreeSequencePointNode()),
            (nameof(IXNodeFacts.SourceText), f => f.SourceText, n => n.TreeSourceText()),
            (nameof(IXNodeFacts.IsScript), f => f.IsScript, n => n.TreeIsScript()),
            (nameof(IXNodeFacts.IsDefine), f => f.IsDefine, n => n.TreeIsDefine()),
            (nameof(IXNodeFacts.EntityMemberData), f => f.EntityMemberData, n => n.TreeEntityMemberData()),
            (nameof(IXNodeFacts.DeclaredMemberData), f => f.DeclaredMemberData, n => n.TreeDeclaredMemberData()),
            (nameof(IXNodeFacts.HasClipperCallingConvention), f => f.HasClipperCallingConvention, n => n.TreeHasClipperCallingConvention()),
            (nameof(IXNodeFacts.OwnMemberData), f => f.OwnMemberData, n => n.TreeOwnMemberData()),
            (nameof(IXNodeFacts.DeclaredParameterCount), f => f.DeclaredParameterCount, n => n.TreeDeclaredParameterCount()),
            (nameof(IXNodeFacts.EnclosingMemberData), f => f.EnclosingMemberData, n => n.TreeEnclosingMemberData()),
            (nameof(IXNodeFacts.IsFoxDefineClass), f => f.IsFoxDefineClass, n => n.TreeIsFoxDefineClass()),
            (nameof(IXNodeFacts.IsMemberAccess), f => f.IsMemberAccess, n => n.TreeIsMemberAccess()),
            (nameof(IXNodeFacts.MemberAccessOperator), f => f.MemberAccessOperator, n => n.TreeMemberAccessOperator()),
            (nameof(IXNodeFacts.MemberAccessNameText), f => f.MemberAccessNameText, n => n.TreeMemberAccessNameText()),
            (nameof(IXNodeFacts.MemberAccessOperatorThroughArrayElement), f => f.MemberAccessOperatorThroughArrayElement, n => n.TreeMemberAccessOperatorThroughArrayElement()),
            (nameof(IXNodeFacts.TypeOrNamespaceText), f => f.TypeOrNamespaceText, n => n.TreeTypeOrNamespaceText()),
            (nameof(IXNodeFacts.InvokedExpression), f => f.InvokedExpression, n => n.TreeInvokedExpression()),
            (nameof(IXNodeFacts.InvokedExpressionText), f => f.InvokedExpressionText, n => n.TreeInvokedExpressionText()),
            (nameof(IXNodeFacts.AssignmentLeft), f => f.AssignmentLeft, n => n.TreeAssignmentLeft()),
            (nameof(IXNodeFacts.AssignmentRight), f => f.AssignmentRight, n => n.TreeAssignmentRight()),
            (nameof(IXNodeFacts.IsCall), f => f.IsCall, n => n.TreeIsCall()),
            (nameof(IXNodeFacts.CallHasRefArguments), f => f.CallHasRefArguments, n => n.TreeCallHasRefArguments()),
            (nameof(IXNodeFacts.MethodCallHasRefArguments), f => f.MethodCallHasRefArguments, n => n.TreeMethodCallHasRefArguments()),
            (nameof(IXNodeFacts.PrimaryCtorCallHasRefArguments), f => f.PrimaryCtorCallHasRefArguments, n => n.TreePrimaryCtorCallHasRefArguments()),
            (nameof(IXNodeFacts.IsNamedArgument), f => f.IsNamedArgument, n => n.TreeIsNamedArgument()),
            (nameof(IXNodeFacts.ArgumentRefOutToken), f => f.ArgumentRefOutToken, n => n.TreeArgumentRefOutToken()),
            (nameof(IXNodeFacts.IsFoxMemberAccess), f => f.IsFoxMemberAccess, n => n.TreeIsFoxMemberAccess()),
            (nameof(IXNodeFacts.IsDotExpression), f => f.IsDotExpression, n => n.TreeIsDotExpression()),
            (nameof(IXNodeFacts.HasMPrefix), f => f.HasMPrefix, n => n.TreeHasMPrefix()),
            (nameof(IXNodeFacts.FoxAreaName), f => f.FoxAreaName, n => n.TreeFoxAreaName()),
            (nameof(IXNodeFacts.FoxFieldName), f => f.FoxFieldName, n => n.TreeFoxFieldName()),
            (nameof(IXNodeFacts.HasThisReference), f => f.HasThisReference, n => n.TreeHasThisReference()),
            (nameof(IXNodeFacts.FoxReceiverIsSimpleName), f => f.FoxReceiverIsSimpleName, n => n.TreeFoxReceiverIsSimpleName()),
            (nameof(IXNodeFacts.SelfOrParentMemberAccess), f => f.SelfOrParentMemberAccess, n => n.TreeSelfOrParentMemberAccess()),
            (nameof(IXNodeFacts.CastForm), f => f.CastForm, n => n.TreeCastForm()),
            (nameof(IXNodeFacts.IsCastClass), f => f.IsCastClass, n => n.TreeIsCastClass()),
            (nameof(IXNodeFacts.EnclosingCastForm), f => f.EnclosingCastForm, n => n.TreeEnclosingCastForm()),
            (nameof(IXNodeFacts.ContainsCast), f => f.ContainsCast, n => n.TreeContainsCast()),
            (nameof(IXNodeFacts.IsNullPtrLiteral), f => f.IsNullPtrLiteral, n => n.TreeIsNullPtrLiteral()),
            (nameof(IXNodeFacts.IsNilLiteral), f => f.IsNilLiteral, n => n.TreeIsNilLiteral()),
            (nameof(IXNodeFacts.LiteralToken), f => f.LiteralToken, n => n.TreeLiteralToken()),
            (nameof(IXNodeFacts.PrimaryFirstToken), f => f.PrimaryFirstToken, n => n.TreePrimaryFirstToken()),
            (nameof(IXNodeFacts.IsAliasedPrimary), f => f.IsAliasedPrimary, n => n.TreeIsAliasedPrimary()),
            (nameof(IXNodeFacts.BinaryOperator), f => f.BinaryOperator, n => n.TreeBinaryOperator()),
            (nameof(IXNodeFacts.BinaryExpressionInCodeblock), f => f.BinaryExpressionInCodeblock, n => n.TreeBinaryExpressionInCodeblock()),
            (nameof(IXNodeFacts.BinaryExpressionThroughWrappers), f => f.BinaryExpressionThroughWrappers, n => n.TreeBinaryExpressionThroughWrappers()),
            (nameof(IXNodeFacts.AssignmentOperator), f => f.AssignmentOperator, n => n.TreeAssignmentOperator()),
            (nameof(IXNodeFacts.IsDefineInitializer), f => f.IsDefineInitializer, n => n.TreeIsDefineInitializer()),
            (nameof(IXNodeFacts.IsDirectArgument), f => f.IsDirectArgument, n => n.TreeIsDirectArgument()),
            (nameof(IXNodeFacts.IsDirectArgumentOrAssignmentOperand), f => f.IsDirectArgumentOrAssignmentOperand, n => n.TreeIsDirectArgumentOrAssignmentOperand()),
            (nameof(IXNodeFacts.ParentIsQoutStatement), f => f.ParentIsQoutStatement, n => n.TreeParentIsQoutStatement()),
            (nameof(IXNodeFacts.IsMissingArgument), f => f.IsMissingArgument, n => n.TreeIsMissingArgument()),
            (nameof(IXNodeFacts.IsRealCodeBlock), f => f.IsRealCodeBlock, n => n.TreeIsRealCodeBlock()),
            (nameof(IXNodeFacts.CodeBlockSource), f => f.CodeBlockSource, n => n.TreeCodeBlockSource()),
            (nameof(IXNodeFacts.IsLocalVariableDeclaration), f => f.IsLocalVariableDeclaration, n => n.TreeIsLocalVariableDeclaration()),
            (nameof(IXNodeFacts.IsClassVarDeclaration), f => f.IsClassVarDeclaration, n => n.TreeIsClassVarDeclaration()),
            (nameof(IXNodeFacts.IsStructMemberDeclaration), f => f.IsStructMemberDeclaration, n => n.TreeIsStructMemberDeclaration()),
            (nameof(IXNodeFacts.DeclarationAsToken), f => f.DeclarationAsToken, n => n.TreeDeclarationAsToken()),
            (nameof(IXNodeFacts.TypedPointerTypeName), f => f.TypedPointerTypeName, n => n.TreeTypedPointerTypeName()),
            (nameof(IXNodeFacts.IsNamedTypedPointer), f => f.IsNamedTypedPointer, n => n.TreeIsNamedTypedPointer()),
            (nameof(IXNodeFacts.DefineName), f => f.DefineName, n => n.TreeDefineName()),
            (nameof(IXNodeFacts.DefineHasType), f => f.DefineHasType, n => n.TreeDefineHasType()),
            (nameof(IXNodeFacts.IsFoxDimensionVariable), f => f.IsFoxDimensionVariable, n => n.TreeIsFoxDimensionVariable()),
            (nameof(IXNodeFacts.IsMethodDeclaration), f => f.IsMethodDeclaration, n => n.TreeIsMethodDeclaration())
        };

        /// <summary>The tree answer of a fact of <see cref="FactTable"/> (the test hook first); false when the fact is not ported.</summary>
        internal bool TryTreeAnswer(string fact, Func<XsNode, object> tree, out object answer)
        {
            answer = TestOverride?.Invoke(fact, this) ?? tree(this);
            return !ReferenceEquals(answer, Unanswered);
        }

        /// <summary>The tree answer of a fact (<paramref name="tree"/>, its <c>Tree*</c> method; the test hook first); false when not ported.</summary>
        private bool Tree<T>(string fact, object tree, out T answer)
        {
            tree = TestOverride?.Invoke(fact, this) ?? tree;
            if (ReferenceEquals(tree, Unanswered))
            {
                answer = default;
                return false;
            }
            answer = (T)tree;
            return true;
        }

        // ---------------------------------------------------------------- IParseTree

        IParseTree IParseTree.Parent => ((IParseTree)Context).Parent;
        ITree ITree.Parent => ((ITree)Context).Parent;
        object ITree.Payload => ((ITree)Context).Payload;
        IParseTree IParseTree.GetChild(int i) => ((IParseTree)Context).GetChild(i);
        ITree ITree.GetChild(int i) => ((ITree)Context).GetChild(i);
        int ITree.ChildCount => ((ITree)Context).ChildCount;
        string ITree.ToStringTree() => ((ITree)Context).ToStringTree();
        Interval ISyntaxTree.SourceInterval => ((ISyntaxTree)Context).SourceInterval;
        T IParseTree.Accept<T>(IParseTreeVisitor<T> visitor) => ((IParseTree)Context).Accept(visitor);
        string IParseTree.GetText() => ((IParseTree)Context).GetText();
        string IParseTree.ToStringTree(Parser parser) => ((IParseTree)Context).ToStringTree(parser);

        // ---------------------------------------------------------------- IXParseTree

        public object CsNode { get; set; }
        public int Position => Tree(nameof(Position), TreePosition(), out int tree) ? tree : Facts.Position;
        public int FullWidth => Tree(nameof(FullWidth), TreeFullWidth(), out int tree) ? tree : Facts.FullWidth;
        public string SourceFileName => Tree(nameof(SourceFileName), TreeSourceFileName(), out string tree) ? tree : Facts.SourceFileName;
        public int Line => Tree(nameof(Line), TreeLine(), out int tree) ? tree : Facts.Line;
        public int Column => Tree(nameof(Column), TreeColumn(), out int tree) ? tree : Facts.Column;
        public XSharpToken SourceSymbol => Tree(nameof(SourceSymbol), TreeSourceSymbol(), out XSharpToken tree) ? tree : Facts.SourceSymbol;
        public Location GetLocation(SyntaxTree syntaxTree) => Facts.GetLocation(syntaxTree);

        // ---------------------------------------------------------------- IXNodeFacts

        IToken IXNodeFacts.FirstToken => Tree(nameof(IXNodeFacts.FirstToken), TreeFirstToken(), out IToken tree) ? tree : Facts.FirstToken;
        IXNodeFacts IXNodeFacts.SequencePointNode => Tree(nameof(IXNodeFacts.SequencePointNode), TreeSequencePointNode(), out IXNodeFacts tree) ? tree : Facts.SequencePointNode;
        string IXNodeFacts.SourceText => Tree(nameof(IXNodeFacts.SourceText), TreeSourceText(), out string tree) ? tree : Facts.SourceText;
        bool IXNodeFacts.IsScript => Tree(nameof(IXNodeFacts.IsScript), TreeIsScript(), out bool tree) ? tree : Facts.IsScript;
        bool IXNodeFacts.IsDefine => Tree(nameof(IXNodeFacts.IsDefine), TreeIsDefine(), out bool tree) ? tree : Facts.IsDefine;
        SyntaxTriviaList IXNodeFacts.GetLeadingTrivia(Microsoft.CodeAnalysis.CSharp.CSharpSyntaxNode parent, Microsoft.CodeAnalysis.CSharp.Syntax.CompilationUnitSyntax cu) => Facts.GetLeadingTrivia(parent, cu);
        SyntaxTriviaList IXNodeFacts.GetFunctionDoc(Microsoft.CodeAnalysis.CSharp.CSharpSyntaxNode node, Microsoft.CodeAnalysis.CSharp.Syntax.CompilationUnitSyntax cu) => Facts.GetFunctionDoc(node, cu);
        MemberData IXNodeFacts.EntityMemberData => Tree(nameof(IXNodeFacts.EntityMemberData), TreeEntityMemberData(), out MemberData tree) ? tree : Facts.EntityMemberData;
        MemberData IXNodeFacts.DeclaredMemberData => Tree(nameof(IXNodeFacts.DeclaredMemberData), TreeDeclaredMemberData(), out MemberData tree) ? tree : Facts.DeclaredMemberData;
        bool? IXNodeFacts.HasClipperCallingConvention => Tree(nameof(IXNodeFacts.HasClipperCallingConvention), TreeHasClipperCallingConvention(), out bool? tree) ? tree : Facts.HasClipperCallingConvention;
        MemberData IXNodeFacts.OwnMemberData => Tree(nameof(IXNodeFacts.OwnMemberData), TreeOwnMemberData(), out MemberData tree) ? tree : Facts.OwnMemberData;
        int IXNodeFacts.DeclaredParameterCount => Tree(nameof(IXNodeFacts.DeclaredParameterCount), TreeDeclaredParameterCount(), out int tree) ? tree : Facts.DeclaredParameterCount;
        MemberData IXNodeFacts.EnclosingMemberData => Tree(nameof(IXNodeFacts.EnclosingMemberData), TreeEnclosingMemberData(), out MemberData tree) ? tree : Facts.EnclosingMemberData;
        void IXNodeFacts.MarkEnclosingMemberHasUndeclared() => Facts.MarkEnclosingMemberHasUndeclared();
        bool IXNodeFacts.IsFoxDefineClass => Tree(nameof(IXNodeFacts.IsFoxDefineClass), TreeIsFoxDefineClass(), out bool tree) ? tree : Facts.IsFoxDefineClass;
        bool IXNodeFacts.IsMemberAccess => Tree(nameof(IXNodeFacts.IsMemberAccess), TreeIsMemberAccess(), out bool tree) ? tree : Facts.IsMemberAccess;
        IToken IXNodeFacts.MemberAccessOperator => Tree(nameof(IXNodeFacts.MemberAccessOperator), TreeMemberAccessOperator(), out IToken tree) ? tree : Facts.MemberAccessOperator;
        string IXNodeFacts.MemberAccessNameText => Tree(nameof(IXNodeFacts.MemberAccessNameText), TreeMemberAccessNameText(), out string tree) ? tree : Facts.MemberAccessNameText;
        IToken IXNodeFacts.MemberAccessOperatorThroughArrayElement => Tree(nameof(IXNodeFacts.MemberAccessOperatorThroughArrayElement), TreeMemberAccessOperatorThroughArrayElement(), out IToken tree) ? tree : Facts.MemberAccessOperatorThroughArrayElement;
        string IXNodeFacts.TypeOrNamespaceText => Tree(nameof(IXNodeFacts.TypeOrNamespaceText), TreeTypeOrNamespaceText(), out string tree) ? tree : Facts.TypeOrNamespaceText;
        IXNodeFacts IXNodeFacts.InvokedExpression => Tree(nameof(IXNodeFacts.InvokedExpression), TreeInvokedExpression(), out IXNodeFacts tree) ? tree : Facts.InvokedExpression;
        string IXNodeFacts.InvokedExpressionText => Tree(nameof(IXNodeFacts.InvokedExpressionText), TreeInvokedExpressionText(), out string tree) ? tree : Facts.InvokedExpressionText;
        IXNodeFacts IXNodeFacts.AssignmentLeft => Tree(nameof(IXNodeFacts.AssignmentLeft), TreeAssignmentLeft(), out IXNodeFacts tree) ? tree : Facts.AssignmentLeft;
        IXNodeFacts IXNodeFacts.AssignmentRight => Tree(nameof(IXNodeFacts.AssignmentRight), TreeAssignmentRight(), out IXNodeFacts tree) ? tree : Facts.AssignmentRight;
        bool IXNodeFacts.IsCall => Tree(nameof(IXNodeFacts.IsCall), TreeIsCall(), out bool tree) ? tree : Facts.IsCall;
        bool IXNodeFacts.CallHasRefArguments => Tree(nameof(IXNodeFacts.CallHasRefArguments), TreeCallHasRefArguments(), out bool tree) ? tree : Facts.CallHasRefArguments;
        bool IXNodeFacts.MethodCallHasRefArguments => Tree(nameof(IXNodeFacts.MethodCallHasRefArguments), TreeMethodCallHasRefArguments(), out bool tree) ? tree : Facts.MethodCallHasRefArguments;
        bool IXNodeFacts.PrimaryCtorCallHasRefArguments => Tree(nameof(IXNodeFacts.PrimaryCtorCallHasRefArguments), TreePrimaryCtorCallHasRefArguments(), out bool tree) ? tree : Facts.PrimaryCtorCallHasRefArguments;
        bool IXNodeFacts.IsNamedArgument => Tree(nameof(IXNodeFacts.IsNamedArgument), TreeIsNamedArgument(), out bool tree) ? tree : Facts.IsNamedArgument;
        IToken IXNodeFacts.ArgumentRefOutToken => Tree(nameof(IXNodeFacts.ArgumentRefOutToken), TreeArgumentRefOutToken(), out IToken tree) ? tree : Facts.ArgumentRefOutToken;
        bool IXNodeFacts.IsFoxMemberAccess => Tree(nameof(IXNodeFacts.IsFoxMemberAccess), TreeIsFoxMemberAccess(), out bool tree) ? tree : Facts.IsFoxMemberAccess;
        bool IXNodeFacts.IsDotExpression => Tree(nameof(IXNodeFacts.IsDotExpression), TreeIsDotExpression(), out bool tree) ? tree : Facts.IsDotExpression;
        bool IXNodeFacts.HasMPrefix => Tree(nameof(IXNodeFacts.HasMPrefix), TreeHasMPrefix(), out bool tree) ? tree : Facts.HasMPrefix;
        string IXNodeFacts.FoxAreaName => Tree(nameof(IXNodeFacts.FoxAreaName), TreeFoxAreaName(), out string tree) ? tree : Facts.FoxAreaName;
        string IXNodeFacts.FoxFieldName => Tree(nameof(IXNodeFacts.FoxFieldName), TreeFoxFieldName(), out string tree) ? tree : Facts.FoxFieldName;
        bool IXNodeFacts.HasThisReference => Tree(nameof(IXNodeFacts.HasThisReference), TreeHasThisReference(), out bool tree) ? tree : Facts.HasThisReference;
        bool IXNodeFacts.FoxReceiverIsSimpleName => Tree(nameof(IXNodeFacts.FoxReceiverIsSimpleName), TreeFoxReceiverIsSimpleName(), out bool tree) ? tree : Facts.FoxReceiverIsSimpleName;
        IXNodeFacts IXNodeFacts.SelfOrParentMemberAccess => Tree(nameof(IXNodeFacts.SelfOrParentMemberAccess), TreeSelfOrParentMemberAccess(), out IXNodeFacts tree) ? tree : Facts.SelfOrParentMemberAccess;
        XCastForm IXNodeFacts.CastForm => Tree(nameof(IXNodeFacts.CastForm), TreeCastForm(), out XCastForm tree) ? tree : Facts.CastForm;
        bool IXNodeFacts.IsCastClass => Tree(nameof(IXNodeFacts.IsCastClass), TreeIsCastClass(), out bool tree) ? tree : Facts.IsCastClass;
        XCastForm IXNodeFacts.EnclosingCastForm => Tree(nameof(IXNodeFacts.EnclosingCastForm), TreeEnclosingCastForm(), out XCastForm tree) ? tree : Facts.EnclosingCastForm;
        bool IXNodeFacts.ContainsCast => Tree(nameof(IXNodeFacts.ContainsCast), TreeContainsCast(), out bool tree) ? tree : Facts.ContainsCast;
        bool IXNodeFacts.IsNullPtrLiteral => Tree(nameof(IXNodeFacts.IsNullPtrLiteral), TreeIsNullPtrLiteral(), out bool tree) ? tree : Facts.IsNullPtrLiteral;
        bool IXNodeFacts.IsNilLiteral => Tree(nameof(IXNodeFacts.IsNilLiteral), TreeIsNilLiteral(), out bool tree) ? tree : Facts.IsNilLiteral;
        IToken IXNodeFacts.LiteralToken => Tree(nameof(IXNodeFacts.LiteralToken), TreeLiteralToken(), out IToken tree) ? tree : Facts.LiteralToken;
        IToken IXNodeFacts.PrimaryFirstToken => Tree(nameof(IXNodeFacts.PrimaryFirstToken), TreePrimaryFirstToken(), out IToken tree) ? tree : Facts.PrimaryFirstToken;
        bool IXNodeFacts.IsAliasedPrimary => Tree(nameof(IXNodeFacts.IsAliasedPrimary), TreeIsAliasedPrimary(), out bool tree) ? tree : Facts.IsAliasedPrimary;
        IToken IXNodeFacts.BinaryOperator => Tree(nameof(IXNodeFacts.BinaryOperator), TreeBinaryOperator(), out IToken tree) ? tree : Facts.BinaryOperator;
        IXNodeFacts IXNodeFacts.BinaryExpressionInCodeblock => Tree(nameof(IXNodeFacts.BinaryExpressionInCodeblock), TreeBinaryExpressionInCodeblock(), out IXNodeFacts tree) ? tree : Facts.BinaryExpressionInCodeblock;
        IXNodeFacts IXNodeFacts.BinaryExpressionThroughWrappers => Tree(nameof(IXNodeFacts.BinaryExpressionThroughWrappers), TreeBinaryExpressionThroughWrappers(), out IXNodeFacts tree) ? tree : Facts.BinaryExpressionThroughWrappers;
        IToken IXNodeFacts.AssignmentOperator => Tree(nameof(IXNodeFacts.AssignmentOperator), TreeAssignmentOperator(), out IToken tree) ? tree : Facts.AssignmentOperator;
        bool IXNodeFacts.IsDefineInitializer => Tree(nameof(IXNodeFacts.IsDefineInitializer), TreeIsDefineInitializer(), out bool tree) ? tree : Facts.IsDefineInitializer;
        bool IXNodeFacts.IsDirectArgument => Tree(nameof(IXNodeFacts.IsDirectArgument), TreeIsDirectArgument(), out bool tree) ? tree : Facts.IsDirectArgument;
        bool IXNodeFacts.IsDirectArgumentOrAssignmentOperand => Tree(nameof(IXNodeFacts.IsDirectArgumentOrAssignmentOperand), TreeIsDirectArgumentOrAssignmentOperand(), out bool tree) ? tree : Facts.IsDirectArgumentOrAssignmentOperand;
        bool IXNodeFacts.ParentIsQoutStatement => Tree(nameof(IXNodeFacts.ParentIsQoutStatement), TreeParentIsQoutStatement(), out bool tree) ? tree : Facts.ParentIsQoutStatement;
        bool IXNodeFacts.IsMissingArgument => Tree(nameof(IXNodeFacts.IsMissingArgument), TreeIsMissingArgument(), out bool tree) ? tree : Facts.IsMissingArgument;
        bool IXNodeFacts.IsRealCodeBlock => Tree(nameof(IXNodeFacts.IsRealCodeBlock), TreeIsRealCodeBlock(), out bool tree) ? tree : Facts.IsRealCodeBlock;
        string IXNodeFacts.CodeBlockSource => Tree(nameof(IXNodeFacts.CodeBlockSource), TreeCodeBlockSource(), out string tree) ? tree : Facts.CodeBlockSource;
        bool IXNodeFacts.IsLocalVariableDeclaration => Tree(nameof(IXNodeFacts.IsLocalVariableDeclaration), TreeIsLocalVariableDeclaration(), out bool tree) ? tree : Facts.IsLocalVariableDeclaration;
        bool IXNodeFacts.IsClassVarDeclaration => Tree(nameof(IXNodeFacts.IsClassVarDeclaration), TreeIsClassVarDeclaration(), out bool tree) ? tree : Facts.IsClassVarDeclaration;
        bool IXNodeFacts.IsStructMemberDeclaration => Tree(nameof(IXNodeFacts.IsStructMemberDeclaration), TreeIsStructMemberDeclaration(), out bool tree) ? tree : Facts.IsStructMemberDeclaration;
        IToken IXNodeFacts.DeclarationAsToken => Tree(nameof(IXNodeFacts.DeclarationAsToken), TreeDeclarationAsToken(), out IToken tree) ? tree : Facts.DeclarationAsToken;
        string IXNodeFacts.TypedPointerTypeName => Tree(nameof(IXNodeFacts.TypedPointerTypeName), TreeTypedPointerTypeName(), out string tree) ? tree : Facts.TypedPointerTypeName;
        bool IXNodeFacts.IsNamedTypedPointer => Tree(nameof(IXNodeFacts.IsNamedTypedPointer), TreeIsNamedTypedPointer(), out bool tree) ? tree : Facts.IsNamedTypedPointer;
        string IXNodeFacts.DefineName => Tree(nameof(IXNodeFacts.DefineName), TreeDefineName(), out string tree) ? tree : Facts.DefineName;
        bool IXNodeFacts.DefineHasType => Tree(nameof(IXNodeFacts.DefineHasType), TreeDefineHasType(), out bool tree) ? tree : Facts.DefineHasType;
        bool IXNodeFacts.IsFoxDimensionVariable => Tree(nameof(IXNodeFacts.IsFoxDimensionVariable), TreeIsFoxDimensionVariable(), out bool tree) ? tree : Facts.IsFoxDimensionVariable;
        bool IXNodeFacts.IsMethodDeclaration => Tree(nameof(IXNodeFacts.IsMethodDeclaration), TreeIsMethodDeclaration(), out bool tree) ? tree : Facts.IsMethodDeclaration;

        // ---------------------------------------------------------------- the new tree's answers (Unanswered: not ported yet)

private object TreePosition() => Unanswered;
        private object TreeFullWidth() => Unanswered;
        private object TreeSourceFileName() => Unanswered;
        private object TreeLine() => Unanswered;
        private object TreeColumn() => Unanswered;
        private object TreeSourceSymbol() => Unanswered;
        private object TreeFirstToken() => Unanswered;
        private object TreeSequencePointNode() => Unanswered;
        private object TreeSourceText() => Unanswered;
        private object TreeIsScript() => Unanswered;
        private object TreeIsDefine() => Unanswered;
        private object TreeEntityMemberData() => Unanswered;
        private object TreeDeclaredMemberData() => Unanswered;
        private object TreeHasClipperCallingConvention() => Unanswered;
        private object TreeOwnMemberData() => Unanswered;
        private object TreeDeclaredParameterCount() => Unanswered;
        private object TreeEnclosingMemberData() => Unanswered;
        private object TreeIsFoxDefineClass() => Unanswered;
        private object TreeIsMemberAccess() => Unanswered;
        private object TreeMemberAccessOperator() => Unanswered;
        private object TreeMemberAccessNameText() => Unanswered;
        private object TreeMemberAccessOperatorThroughArrayElement() => Unanswered;
        private object TreeTypeOrNamespaceText() => Unanswered;
        private object TreeInvokedExpression() => Unanswered;
        private object TreeInvokedExpressionText() => Unanswered;
        private object TreeAssignmentLeft() => Unanswered;
        private object TreeAssignmentRight() => Unanswered;
        private object TreeIsCall() => Unanswered;
        private object TreeCallHasRefArguments() => Unanswered;
        private object TreeMethodCallHasRefArguments() => Unanswered;
        private object TreePrimaryCtorCallHasRefArguments() => Unanswered;
        private object TreeIsNamedArgument() => Unanswered;
        private object TreeArgumentRefOutToken() => Unanswered;
        private object TreeIsFoxMemberAccess() => Unanswered;
        private object TreeIsDotExpression() => Unanswered;
        private object TreeHasMPrefix() => Unanswered;
        private object TreeFoxAreaName() => Unanswered;
        private object TreeFoxFieldName() => Unanswered;
        private object TreeHasThisReference() => Unanswered;
        private object TreeFoxReceiverIsSimpleName() => Unanswered;
        private object TreeSelfOrParentMemberAccess() => Unanswered;
        private object TreeCastForm() => Unanswered;
        private object TreeIsCastClass() => Unanswered;
        private object TreeEnclosingCastForm() => Unanswered;
        private object TreeContainsCast() => Unanswered;
        private object TreeIsNullPtrLiteral() => Unanswered;
        private object TreeIsNilLiteral() => Unanswered;
        private object TreeLiteralToken() => Unanswered;
        private object TreePrimaryFirstToken() => Unanswered;
        private object TreeIsAliasedPrimary() => Unanswered;
        private object TreeBinaryOperator() => Unanswered;
        private object TreeBinaryExpressionInCodeblock() => Unanswered;
        private object TreeBinaryExpressionThroughWrappers() => Unanswered;
        private object TreeAssignmentOperator() => Unanswered;
        private object TreeIsDefineInitializer() => Unanswered;
        private object TreeIsDirectArgument() => Unanswered;
        private object TreeIsDirectArgumentOrAssignmentOperand() => Unanswered;
        private object TreeParentIsQoutStatement() => Unanswered;
        private object TreeIsMissingArgument() => Unanswered;
        private object TreeIsRealCodeBlock() => Unanswered;
        private object TreeCodeBlockSource() => Unanswered;
        private object TreeIsLocalVariableDeclaration() => Unanswered;
        private object TreeIsClassVarDeclaration() => Unanswered;
        private object TreeIsStructMemberDeclaration() => Unanswered;
        private object TreeDeclarationAsToken() => Unanswered;
        private object TreeTypedPointerTypeName() => Unanswered;
        private object TreeIsNamedTypedPointer() => Unanswered;
        private object TreeDefineName() => Unanswered;
        private object TreeDefineHasType() => Unanswered;
        private object TreeIsFoxDimensionVariable() => Unanswered;
        private object TreeIsMethodDeclaration() => Unanswered;
    }
}
