//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable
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
        public int Position => Facts.Position;
        public int FullWidth => Facts.FullWidth;
        public string SourceFileName => Facts.SourceFileName;
        public int Line => Facts.Line;
        public int Column => Facts.Column;
        public XSharpToken SourceSymbol => Facts.SourceSymbol;
        public Location GetLocation(SyntaxTree syntaxTree) => Facts.GetLocation(syntaxTree);

        // ---------------------------------------------------------------- IXNodeFacts

        IToken IXNodeFacts.FirstToken => Facts.FirstToken;
        IXNodeFacts IXNodeFacts.SequencePointNode => Facts.SequencePointNode;
        string IXNodeFacts.SourceText => Facts.SourceText;
        bool IXNodeFacts.IsScript => Facts.IsScript;
        bool IXNodeFacts.IsDefine => Facts.IsDefine;
        SyntaxTriviaList IXNodeFacts.GetLeadingTrivia(Microsoft.CodeAnalysis.CSharp.CSharpSyntaxNode parent, Microsoft.CodeAnalysis.CSharp.Syntax.CompilationUnitSyntax cu) => Facts.GetLeadingTrivia(parent, cu);
        SyntaxTriviaList IXNodeFacts.GetFunctionDoc(Microsoft.CodeAnalysis.CSharp.CSharpSyntaxNode node, Microsoft.CodeAnalysis.CSharp.Syntax.CompilationUnitSyntax cu) => Facts.GetFunctionDoc(node, cu);
        MemberData IXNodeFacts.EntityMemberData => Facts.EntityMemberData;
        MemberData IXNodeFacts.DeclaredMemberData => Facts.DeclaredMemberData;
        bool? IXNodeFacts.HasClipperCallingConvention => Facts.HasClipperCallingConvention;
        MemberData IXNodeFacts.OwnMemberData => Facts.OwnMemberData;
        int IXNodeFacts.DeclaredParameterCount => Facts.DeclaredParameterCount;
        MemberData IXNodeFacts.EnclosingMemberData => Facts.EnclosingMemberData;
        void IXNodeFacts.MarkEnclosingMemberHasUndeclared() => Facts.MarkEnclosingMemberHasUndeclared();
        bool IXNodeFacts.IsFoxDefineClass => Facts.IsFoxDefineClass;
        bool IXNodeFacts.IsMemberAccess => Facts.IsMemberAccess;
        IToken IXNodeFacts.MemberAccessOperator => Facts.MemberAccessOperator;
        string IXNodeFacts.MemberAccessNameText => Facts.MemberAccessNameText;
        IToken IXNodeFacts.MemberAccessOperatorThroughArrayElement => Facts.MemberAccessOperatorThroughArrayElement;
        string IXNodeFacts.TypeOrNamespaceText => Facts.TypeOrNamespaceText;
        IXNodeFacts IXNodeFacts.InvokedExpression => Facts.InvokedExpression;
        string IXNodeFacts.InvokedExpressionText => Facts.InvokedExpressionText;
        IXNodeFacts IXNodeFacts.AssignmentLeft => Facts.AssignmentLeft;
        IXNodeFacts IXNodeFacts.AssignmentRight => Facts.AssignmentRight;
        bool IXNodeFacts.IsCall => Facts.IsCall;
        bool IXNodeFacts.CallHasRefArguments => Facts.CallHasRefArguments;
        bool IXNodeFacts.MethodCallHasRefArguments => Facts.MethodCallHasRefArguments;
        bool IXNodeFacts.PrimaryCtorCallHasRefArguments => Facts.PrimaryCtorCallHasRefArguments;
        bool IXNodeFacts.IsNamedArgument => Facts.IsNamedArgument;
        IToken IXNodeFacts.ArgumentRefOutToken => Facts.ArgumentRefOutToken;
        bool IXNodeFacts.IsFoxMemberAccess => Facts.IsFoxMemberAccess;
        bool IXNodeFacts.IsDotExpression => Facts.IsDotExpression;
        bool IXNodeFacts.HasMPrefix => Facts.HasMPrefix;
        string IXNodeFacts.FoxAreaName => Facts.FoxAreaName;
        string IXNodeFacts.FoxFieldName => Facts.FoxFieldName;
        bool IXNodeFacts.HasThisReference => Facts.HasThisReference;
        bool IXNodeFacts.FoxReceiverIsSimpleName => Facts.FoxReceiverIsSimpleName;
        IXNodeFacts IXNodeFacts.SelfOrParentMemberAccess => Facts.SelfOrParentMemberAccess;
        XCastForm IXNodeFacts.CastForm => Facts.CastForm;
        bool IXNodeFacts.IsCastClass => Facts.IsCastClass;
        XCastForm IXNodeFacts.EnclosingCastForm => Facts.EnclosingCastForm;
        bool IXNodeFacts.ContainsCast => Facts.ContainsCast;
        bool IXNodeFacts.IsNullPtrLiteral => Facts.IsNullPtrLiteral;
        bool IXNodeFacts.IsNilLiteral => Facts.IsNilLiteral;
        IToken IXNodeFacts.LiteralToken => Facts.LiteralToken;
        IToken IXNodeFacts.PrimaryFirstToken => Facts.PrimaryFirstToken;
        bool IXNodeFacts.IsAliasedPrimary => Facts.IsAliasedPrimary;
        IToken IXNodeFacts.BinaryOperator => Facts.BinaryOperator;
        IXNodeFacts IXNodeFacts.BinaryExpressionInCodeblock => Facts.BinaryExpressionInCodeblock;
        IXNodeFacts IXNodeFacts.BinaryExpressionThroughWrappers => Facts.BinaryExpressionThroughWrappers;
        IToken IXNodeFacts.AssignmentOperator => Facts.AssignmentOperator;
        bool IXNodeFacts.IsDefineInitializer => Facts.IsDefineInitializer;
        bool IXNodeFacts.IsDirectArgument => Facts.IsDirectArgument;
        bool IXNodeFacts.IsDirectArgumentOrAssignmentOperand => Facts.IsDirectArgumentOrAssignmentOperand;
        bool IXNodeFacts.ParentIsQoutStatement => Facts.ParentIsQoutStatement;
        bool IXNodeFacts.IsMissingArgument => Facts.IsMissingArgument;
        bool IXNodeFacts.IsRealCodeBlock => Facts.IsRealCodeBlock;
        string IXNodeFacts.CodeBlockSource => Facts.CodeBlockSource;
        bool IXNodeFacts.IsLocalVariableDeclaration => Facts.IsLocalVariableDeclaration;
        bool IXNodeFacts.IsClassVarDeclaration => Facts.IsClassVarDeclaration;
        bool IXNodeFacts.IsStructMemberDeclaration => Facts.IsStructMemberDeclaration;
        IToken IXNodeFacts.DeclarationAsToken => Facts.DeclarationAsToken;
        string IXNodeFacts.TypedPointerTypeName => Facts.TypedPointerTypeName;
        bool IXNodeFacts.IsNamedTypedPointer => Facts.IsNamedTypedPointer;
        string IXNodeFacts.DefineName => Facts.DefineName;
        bool IXNodeFacts.DefineHasType => Facts.DefineHasType;
        bool IXNodeFacts.IsFoxDimensionVariable => Facts.IsFoxDimensionVariable;
        bool IXNodeFacts.IsMethodDeclaration => Facts.IsMethodDeclaration;
    }
}
