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
using Antlr4.Runtime.Tree;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis;

namespace XSharp.Syntax.Bridge
{
    /// <summary>
    /// The side object of a bridged context: one per context that has an <see cref="XsOrigin"/>, also when two contexts are built
    /// from one node (keyed like <see cref="XsLowerTable"/>: node, stream ordinal and role). It takes the context's place as the
    /// source of the C# nodes the tree transformation generates. Every fact is answered from the new tree (its <c>Tree*</c>
    /// method); <see cref="Context"/> answers only the cases a <c>Tree*</c> method leaves <see cref="Unanswered"/>, each of which
    /// is documented at that method.
    /// </summary>
    internal sealed partial class XsNode : IXNodeFacts, IXLowerNode
    {
        internal XsNode(XsOrigin origin, XsRole role, XSharpParserRuleContext context)
            : this(origin, role, context, isLinkTarget: true)
        {
        }

        private XsNode(XsOrigin origin, XsRole role, XSharpParserRuleContext context, bool isLinkTarget)
        {
            Origin = origin;
            Role = role;
            Context = context;
            IsLinkTarget = isLinkTarget;
        }

        /// <summary>
        /// A carrier: the side object of a context the bridge registers without one of its own (<see cref="XsLowerTable.Register"/>),
        /// built from the registration key. It carries the result (<see cref="CsNode"/>) and the state of <see cref="IXLowerNode"/>,
        /// both kept by its context, so the transformation can read every child through a side object; it answers every fact from
        /// its context (the facts check compares only its result) and is not the XNode of the generated nodes (<see cref="IsLinkTarget"/>).
        /// </summary>
        internal static XsNode Carrier(XsOrigin origin, XsRole role, XSharpParserRuleContext context)
            => new XsNode(origin, role, context, isLinkTarget: false);

        /// <summary>
        /// Is this side object the XNode of the nodes generated from its context (<c>LinkTarget</c>)? True for the side objects the
        /// bridge creates with an origin, false for a carrier (<see cref="Carrier"/>), whose context stays the XNode.
        /// </summary>
        internal bool IsLinkTarget { get; }

        private List<(GreenNode Node, int Ordinal, XsRole Role)> _carrierKeys;

        /// <summary>A further key a carrier's context is registered with (the first is the carrier's origin and role).</summary>
        internal void AddCarrierKey((GreenNode Node, int Ordinal, XsRole Role) key) => (_carrierKeys ??= new List<(GreenNode, int, XsRole)>()).Add(key);

        /// <summary>The keys a carrier's context is registered with.</summary>
        internal IEnumerable<(GreenNode Node, int Ordinal, XsRole Role)> CarrierKeys
        {
            get
            {
                yield return (Origin.Green, Origin.Ordinal, Role);
                if (_carrierKeys != null)
                {
                    foreach (var key in _carrierKeys)
                    {
                        yield return key;
                    }
                }
            }
        }

        /// <summary>The node and stream ordinal the context was built from.</summary>
        internal XsOrigin Origin { get; }

        /// <summary>Which of the node's contexts this is; set when the bridge registers the context (<see cref="Register"/>).</summary>
        internal XsRole Role { get; private set; }

        /// <summary>The context this side object belongs to.</summary>
        internal XSharpParserRuleContext Context { get; }

        /// <summary>The kind of the node the context was built from (<see cref="Origin"/>), for type tests on the side object.</summary>
        internal XsSyntaxKind Kind => (XsSyntaxKind)Origin.Green.RawKind;

        private IXNodeFacts Facts => Context;

        // ---------------------------------------------------------------- tree answers

        /// <summary>
        /// The answer of a <c>Tree*</c> method for a case the new tree does not answer (documented at the method, mostly where the
        /// context's answer throws or is set by the transformation): the context answers it.
        /// </summary>
        private static readonly object Unanswered = new object();

        /// <summary>
        /// Test hook: called with the fact's name before its tree answer is used; a non-null result replaces the tree answer (a
        /// planted difference for the facts check). Null outside the tests.
        /// </summary>
        internal static Func<string, XsNode, object> TestOverride;

        /// <summary>
        /// The parameterless facts (<see cref="IXNodeFacts"/> and <see cref="IXParseTree"/>, without the <c>CsNode</c> state): name, the
        /// answer of a context and the answer of the new tree (<see cref="Unanswered"/> in a case it does not answer). Read by
        /// <see cref="XsFactsCheck"/>, which compares the two answers directly (not the members below, which use the tree answer).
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
            (nameof(IXNodeFacts.FoxInheritableProperties), f => f.FoxInheritableProperties, n => n.TreeFoxInheritableProperties()),
            (nameof(IXNodeFacts.IsFoxClassField), f => f.IsFoxClassField, n => n.TreeIsFoxClassField()),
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

        /// <summary>The tree answer of a fact of <see cref="FactTable"/> (the test hook first); false when the tree leaves the case unanswered.</summary>
        internal bool TryTreeAnswer(string fact, Func<XsNode, object> tree, out object answer)
        {
            answer = TestOverride?.Invoke(fact, this) ?? tree(this);
            return !ReferenceEquals(answer, Unanswered);
        }

        /// <summary>
        /// The tree answer of a fact (<paramref name="tree"/>, its <c>Tree*</c> method; the test hook first); false when the tree leaves
        /// the case unanswered. The facts below use the tree answer and ask the context only then.
        /// </summary>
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

        // ---------------------------------------------------------------- state the transformation sets, written through to the context

        /// <summary>An attribute the transformation removed ([Extension], [ParamArray]): the flag of its context, which the ANTLR path reads too.</summary>
        internal bool IsRemovedAttribute => ((XSharpParser.AttributeContext)Context).Removed;

        /// <summary>Marks an attribute as removed (<see cref="IsRemovedAttribute"/>), on its context.</summary>
        internal void MarkAttributeRemoved() => ((XSharpParser.AttributeContext)Context).Removed = true;

        /// <summary>The modifiers of a parameter with [ParamArray] read as PARAMS: the flag of the <c>parameterDeclMods</c> context, which __SIG__ reads too.</summary>
        internal bool IsParams => ((XSharpParser.ParameterDeclModsContext)Context).IsParams;

        /// <summary>Marks the modifiers of a parameter as PARAMS (<see cref="IsParams"/>), on its context.</summary>
        internal void MarkParams() => ((XSharpParser.ParameterDeclModsContext)Context).IsParams = true;

        /// <summary>The SELF a parameter gets for [Extension] (set on its context in EnterParameter), null without one.</summary>
        internal IToken ExtensionSelf => ((XSharpParser.ParameterContext)Context).ExtensionSelf;

        /// <summary>
        /// The side object of the namespace around a namespace, null at the top. The <c>entity</c> between them is a carrier without
        /// a side object, so <see cref="Parent"/> of a nested namespace is null; the bridge nests the contexts
        /// <c>namespace_ / entity / namespace_</c>.
        /// </summary>
        internal XsNode EnclosingNamespace
            => Context.Parent is XSharpParser.EntityContext { Parent: XSharpParser.Namespace_Context outer } ? outer.XsNode : null;

        /// <summary>
        /// The argument list of a constructor chain, read on the chain's carrier: the bridge does not register it (with one argument
        /// its node is the argument's). Its side object, or its context when it has none (an empty list); null without a list.
        /// </summary>
        internal IXParseTree ChainArguments
            => ((XSharpParser.ConstructorchainContext)Context).ArgList is { } args ? (IXParseTree)args.XsNode ?? args : null;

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

        private object _csNode;

        /// <summary>The transformation's result; a carrier's is its context's (one holder, always in sync).</summary>
        public object CsNode
        {
            get => IsLinkTarget ? _csNode : Context.CsNode;
            set
            {
                if (IsLinkTarget)
                {
                    _csNode = value;
                }
                else
                {
                    Context.CsNode = value;
                }
            }
        }
        public int Position => IsLinkTarget && Tree(nameof(Position), TreePosition(), out int tree) ? tree : Facts.Position;
        public int FullWidth => IsLinkTarget && Tree(nameof(FullWidth), TreeFullWidth(), out int tree) ? tree : Facts.FullWidth;
        public string SourceFileName => IsLinkTarget && Tree(nameof(SourceFileName), TreeSourceFileName(), out string tree) ? tree : Facts.SourceFileName;
        public int Line => IsLinkTarget && Tree(nameof(Line), TreeLine(), out int tree) ? tree : Facts.Line;
        public int Column => IsLinkTarget && Tree(nameof(Column), TreeColumn(), out int tree) ? tree : Facts.Column;
        public XSharpToken SourceSymbol => IsLinkTarget && Tree(nameof(SourceSymbol), TreeSourceSymbol(), out XSharpToken tree) ? tree : Facts.SourceSymbol;
        public Location GetLocation(SyntaxTree syntaxTree) => Facts.GetLocation(syntaxTree);

        // ---------------------------------------------------------------- IXNodeFacts

        IToken IXNodeFacts.FirstToken => IsLinkTarget && Tree(nameof(IXNodeFacts.FirstToken), TreeFirstToken(), out IToken tree) ? tree : Facts.FirstToken;
        IXNodeFacts IXNodeFacts.SequencePointNode => IsLinkTarget && Tree(nameof(IXNodeFacts.SequencePointNode), TreeSequencePointNode(), out IXNodeFacts tree) ? tree : Facts.SequencePointNode;
        string IXNodeFacts.SourceText => IsLinkTarget && Tree(nameof(IXNodeFacts.SourceText), TreeSourceText(), out string tree) ? tree : Facts.SourceText;
        bool IXNodeFacts.IsScript => IsLinkTarget && Tree(nameof(IXNodeFacts.IsScript), TreeIsScript(), out bool tree) ? tree : Facts.IsScript;
        bool IXNodeFacts.IsDefine => IsLinkTarget && Tree(nameof(IXNodeFacts.IsDefine), TreeIsDefine(), out bool tree) ? tree : Facts.IsDefine;
        SyntaxTriviaList IXNodeFacts.GetLeadingTrivia(Microsoft.CodeAnalysis.CSharp.CSharpSyntaxNode parent, Microsoft.CodeAnalysis.CSharp.Syntax.CompilationUnitSyntax cu) => XSharpParserRuleContext.LeadingTrivia(parent, cu);
        SyntaxTriviaList IXNodeFacts.GetFunctionDoc(Microsoft.CodeAnalysis.CSharp.CSharpSyntaxNode node, Microsoft.CodeAnalysis.CSharp.Syntax.CompilationUnitSyntax cu) => XSharpParserRuleContext.FunctionDoc(node, cu);
        MemberData IXNodeFacts.EntityMemberData => IsLinkTarget && Tree(nameof(IXNodeFacts.EntityMemberData), TreeEntityMemberData(), out MemberData tree) ? tree : Facts.EntityMemberData;
        MemberData IXNodeFacts.DeclaredMemberData => IsLinkTarget && Tree(nameof(IXNodeFacts.DeclaredMemberData), TreeDeclaredMemberData(), out MemberData tree) ? tree : Facts.DeclaredMemberData;
        bool? IXNodeFacts.HasClipperCallingConvention => IsLinkTarget && Tree(nameof(IXNodeFacts.HasClipperCallingConvention), TreeHasClipperCallingConvention(), out bool? tree) ? tree : Facts.HasClipperCallingConvention;
        MemberData IXNodeFacts.OwnMemberData => IsLinkTarget && Tree(nameof(IXNodeFacts.OwnMemberData), TreeOwnMemberData(), out MemberData tree) ? tree : Facts.OwnMemberData;
        int IXNodeFacts.DeclaredParameterCount => IsLinkTarget && Tree(nameof(IXNodeFacts.DeclaredParameterCount), TreeDeclaredParameterCount(), out int tree) ? tree : Facts.DeclaredParameterCount;
        MemberData IXNodeFacts.EnclosingMemberData => IsLinkTarget && Tree(nameof(IXNodeFacts.EnclosingMemberData), TreeEnclosingMemberData(), out MemberData tree) ? tree : Facts.EnclosingMemberData;
        void IXNodeFacts.MarkEnclosingMemberHasUndeclared()
        {
            // the member the tree chooses (this declaration or the enclosing one), the same member data as the context's walk
            // (a carrier answers every fact from its context)
            if (IsLinkTarget && TryMarkTarget(out var target))
            {
                if (target != null)
                {
                    target.HasUndeclared = true;
                }
            }
            else
            {
                Facts.MarkEnclosingMemberHasUndeclared();
            }
        }
        bool IXNodeFacts.IsFoxDefineClass => IsLinkTarget && Tree(nameof(IXNodeFacts.IsFoxDefineClass), TreeIsFoxDefineClass(), out bool tree) ? tree : Facts.IsFoxDefineClass;
        HashSet<string> IXNodeFacts.FoxInheritableProperties => IsLinkTarget && Tree(nameof(IXNodeFacts.FoxInheritableProperties), TreeFoxInheritableProperties(), out HashSet<string> tree) ? tree : Facts.FoxInheritableProperties;
        bool IXNodeFacts.IsFoxClassField => IsLinkTarget && Tree(nameof(IXNodeFacts.IsFoxClassField), TreeIsFoxClassField(), out bool tree) ? tree : Facts.IsFoxClassField;
        bool IXNodeFacts.IsMemberAccess => IsLinkTarget && Tree(nameof(IXNodeFacts.IsMemberAccess), TreeIsMemberAccess(), out bool tree) ? tree : Facts.IsMemberAccess;
        IToken IXNodeFacts.MemberAccessOperator => IsLinkTarget && Tree(nameof(IXNodeFacts.MemberAccessOperator), TreeMemberAccessOperator(), out IToken tree) ? tree : Facts.MemberAccessOperator;
        string IXNodeFacts.MemberAccessNameText => IsLinkTarget && Tree(nameof(IXNodeFacts.MemberAccessNameText), TreeMemberAccessNameText(), out string tree) ? tree : Facts.MemberAccessNameText;
        IToken IXNodeFacts.MemberAccessOperatorThroughArrayElement => IsLinkTarget && Tree(nameof(IXNodeFacts.MemberAccessOperatorThroughArrayElement), TreeMemberAccessOperatorThroughArrayElement(), out IToken tree) ? tree : Facts.MemberAccessOperatorThroughArrayElement;
        string IXNodeFacts.TypeOrNamespaceText => IsLinkTarget && Tree(nameof(IXNodeFacts.TypeOrNamespaceText), TreeTypeOrNamespaceText(), out string tree) ? tree : Facts.TypeOrNamespaceText;
        IXNodeFacts IXNodeFacts.InvokedExpression => IsLinkTarget && Tree(nameof(IXNodeFacts.InvokedExpression), TreeInvokedExpression(), out IXNodeFacts tree) ? tree : Facts.InvokedExpression;
        string IXNodeFacts.InvokedExpressionText => IsLinkTarget && Tree(nameof(IXNodeFacts.InvokedExpressionText), TreeInvokedExpressionText(), out string tree) ? tree : Facts.InvokedExpressionText;
        IXNodeFacts IXNodeFacts.AssignmentLeft => IsLinkTarget && Tree(nameof(IXNodeFacts.AssignmentLeft), TreeAssignmentLeft(), out IXNodeFacts tree) ? tree : Facts.AssignmentLeft;
        IXNodeFacts IXNodeFacts.AssignmentRight => IsLinkTarget && Tree(nameof(IXNodeFacts.AssignmentRight), TreeAssignmentRight(), out IXNodeFacts tree) ? tree : Facts.AssignmentRight;
        bool IXNodeFacts.IsCall => IsLinkTarget && Tree(nameof(IXNodeFacts.IsCall), TreeIsCall(), out bool tree) ? tree : Facts.IsCall;
        bool IXNodeFacts.CallHasRefArguments => IsLinkTarget && Tree(nameof(IXNodeFacts.CallHasRefArguments), TreeCallHasRefArguments(), out bool tree) ? tree : Facts.CallHasRefArguments;
        bool IXNodeFacts.MethodCallHasRefArguments => IsLinkTarget && Tree(nameof(IXNodeFacts.MethodCallHasRefArguments), TreeMethodCallHasRefArguments(), out bool tree) ? tree : Facts.MethodCallHasRefArguments;
        bool IXNodeFacts.PrimaryCtorCallHasRefArguments => IsLinkTarget && Tree(nameof(IXNodeFacts.PrimaryCtorCallHasRefArguments), TreePrimaryCtorCallHasRefArguments(), out bool tree) ? tree : Facts.PrimaryCtorCallHasRefArguments;
        bool IXNodeFacts.IsNamedArgument => IsLinkTarget && Tree(nameof(IXNodeFacts.IsNamedArgument), TreeIsNamedArgument(), out bool tree) ? tree : Facts.IsNamedArgument;
        IToken IXNodeFacts.ArgumentRefOutToken => IsLinkTarget && Tree(nameof(IXNodeFacts.ArgumentRefOutToken), TreeArgumentRefOutToken(), out IToken tree) ? tree : Facts.ArgumentRefOutToken;
        bool IXNodeFacts.IsFoxMemberAccess => IsLinkTarget && Tree(nameof(IXNodeFacts.IsFoxMemberAccess), TreeIsFoxMemberAccess(), out bool tree) ? tree : Facts.IsFoxMemberAccess;
        bool IXNodeFacts.IsDotExpression => IsLinkTarget && Tree(nameof(IXNodeFacts.IsDotExpression), TreeIsDotExpression(), out bool tree) ? tree : Facts.IsDotExpression;
        bool IXNodeFacts.HasMPrefix => IsLinkTarget && Tree(nameof(IXNodeFacts.HasMPrefix), TreeHasMPrefix(), out bool tree) ? tree : Facts.HasMPrefix;
        string IXNodeFacts.FoxAreaName => IsLinkTarget && Tree(nameof(IXNodeFacts.FoxAreaName), TreeFoxAreaName(), out string tree) ? tree : Facts.FoxAreaName;
        string IXNodeFacts.FoxFieldName => IsLinkTarget && Tree(nameof(IXNodeFacts.FoxFieldName), TreeFoxFieldName(), out string tree) ? tree : Facts.FoxFieldName;
        bool IXNodeFacts.HasThisReference => IsLinkTarget && Tree(nameof(IXNodeFacts.HasThisReference), TreeHasThisReference(), out bool tree) ? tree : Facts.HasThisReference;
        bool IXNodeFacts.FoxReceiverIsSimpleName => IsLinkTarget && Tree(nameof(IXNodeFacts.FoxReceiverIsSimpleName), TreeFoxReceiverIsSimpleName(), out bool tree) ? tree : Facts.FoxReceiverIsSimpleName;
        IXNodeFacts IXNodeFacts.SelfOrParentMemberAccess => IsLinkTarget && Tree(nameof(IXNodeFacts.SelfOrParentMemberAccess), TreeSelfOrParentMemberAccess(), out IXNodeFacts tree) ? tree : Facts.SelfOrParentMemberAccess;
        XCastForm IXNodeFacts.CastForm => IsLinkTarget && Tree(nameof(IXNodeFacts.CastForm), TreeCastForm(), out XCastForm tree) ? tree : Facts.CastForm;
        bool IXNodeFacts.IsCastClass => IsLinkTarget && Tree(nameof(IXNodeFacts.IsCastClass), TreeIsCastClass(), out bool tree) ? tree : Facts.IsCastClass;
        XCastForm IXNodeFacts.EnclosingCastForm => IsLinkTarget && Tree(nameof(IXNodeFacts.EnclosingCastForm), TreeEnclosingCastForm(), out XCastForm tree) ? tree : Facts.EnclosingCastForm;
        bool IXNodeFacts.ContainsCast => IsLinkTarget && Tree(nameof(IXNodeFacts.ContainsCast), TreeContainsCast(), out bool tree) ? tree : Facts.ContainsCast;
        bool IXNodeFacts.IsNullPtrLiteral => IsLinkTarget && Tree(nameof(IXNodeFacts.IsNullPtrLiteral), TreeIsNullPtrLiteral(), out bool tree) ? tree : Facts.IsNullPtrLiteral;
        bool IXNodeFacts.IsNilLiteral => IsLinkTarget && Tree(nameof(IXNodeFacts.IsNilLiteral), TreeIsNilLiteral(), out bool tree) ? tree : Facts.IsNilLiteral;
        IToken IXNodeFacts.LiteralToken => IsLinkTarget && Tree(nameof(IXNodeFacts.LiteralToken), TreeLiteralToken(), out IToken tree) ? tree : Facts.LiteralToken;
        IToken IXNodeFacts.PrimaryFirstToken => IsLinkTarget && Tree(nameof(IXNodeFacts.PrimaryFirstToken), TreePrimaryFirstToken(), out IToken tree) ? tree : Facts.PrimaryFirstToken;
        bool IXNodeFacts.IsAliasedPrimary => IsLinkTarget && Tree(nameof(IXNodeFacts.IsAliasedPrimary), TreeIsAliasedPrimary(), out bool tree) ? tree : Facts.IsAliasedPrimary;
        IToken IXNodeFacts.BinaryOperator => IsLinkTarget && Tree(nameof(IXNodeFacts.BinaryOperator), TreeBinaryOperator(), out IToken tree) ? tree : Facts.BinaryOperator;
        IXNodeFacts IXNodeFacts.BinaryExpressionInCodeblock => IsLinkTarget && Tree(nameof(IXNodeFacts.BinaryExpressionInCodeblock), TreeBinaryExpressionInCodeblock(), out IXNodeFacts tree) ? tree : Facts.BinaryExpressionInCodeblock;
        IXNodeFacts IXNodeFacts.BinaryExpressionThroughWrappers => IsLinkTarget && Tree(nameof(IXNodeFacts.BinaryExpressionThroughWrappers), TreeBinaryExpressionThroughWrappers(), out IXNodeFacts tree) ? tree : Facts.BinaryExpressionThroughWrappers;
        IToken IXNodeFacts.AssignmentOperator => IsLinkTarget && Tree(nameof(IXNodeFacts.AssignmentOperator), TreeAssignmentOperator(), out IToken tree) ? tree : Facts.AssignmentOperator;
        bool IXNodeFacts.IsDefineInitializer => IsLinkTarget && Tree(nameof(IXNodeFacts.IsDefineInitializer), TreeIsDefineInitializer(), out bool tree) ? tree : Facts.IsDefineInitializer;
        bool IXNodeFacts.IsDirectArgument => IsLinkTarget && Tree(nameof(IXNodeFacts.IsDirectArgument), TreeIsDirectArgument(), out bool tree) ? tree : Facts.IsDirectArgument;
        bool IXNodeFacts.IsDirectArgumentOrAssignmentOperand => IsLinkTarget && Tree(nameof(IXNodeFacts.IsDirectArgumentOrAssignmentOperand), TreeIsDirectArgumentOrAssignmentOperand(), out bool tree) ? tree : Facts.IsDirectArgumentOrAssignmentOperand;
        bool IXNodeFacts.ParentIsQoutStatement => IsLinkTarget && Tree(nameof(IXNodeFacts.ParentIsQoutStatement), TreeParentIsQoutStatement(), out bool tree) ? tree : Facts.ParentIsQoutStatement;
        bool IXNodeFacts.IsMissingArgument => IsLinkTarget && Tree(nameof(IXNodeFacts.IsMissingArgument), TreeIsMissingArgument(), out bool tree) ? tree : Facts.IsMissingArgument;
        bool IXNodeFacts.IsRealCodeBlock => IsLinkTarget && Tree(nameof(IXNodeFacts.IsRealCodeBlock), TreeIsRealCodeBlock(), out bool tree) ? tree : Facts.IsRealCodeBlock;
        string IXNodeFacts.CodeBlockSource => IsLinkTarget && Tree(nameof(IXNodeFacts.CodeBlockSource), TreeCodeBlockSource(), out string tree) ? tree : Facts.CodeBlockSource;
        bool IXNodeFacts.IsLocalVariableDeclaration => IsLinkTarget && Tree(nameof(IXNodeFacts.IsLocalVariableDeclaration), TreeIsLocalVariableDeclaration(), out bool tree) ? tree : Facts.IsLocalVariableDeclaration;
        bool IXNodeFacts.IsClassVarDeclaration => IsLinkTarget && Tree(nameof(IXNodeFacts.IsClassVarDeclaration), TreeIsClassVarDeclaration(), out bool tree) ? tree : Facts.IsClassVarDeclaration;
        bool IXNodeFacts.IsStructMemberDeclaration => IsLinkTarget && Tree(nameof(IXNodeFacts.IsStructMemberDeclaration), TreeIsStructMemberDeclaration(), out bool tree) ? tree : Facts.IsStructMemberDeclaration;
        IToken IXNodeFacts.DeclarationAsToken => IsLinkTarget && Tree(nameof(IXNodeFacts.DeclarationAsToken), TreeDeclarationAsToken(), out IToken tree) ? tree : Facts.DeclarationAsToken;
        string IXNodeFacts.TypedPointerTypeName => IsLinkTarget && Tree(nameof(IXNodeFacts.TypedPointerTypeName), TreeTypedPointerTypeName(), out string tree) ? tree : Facts.TypedPointerTypeName;
        bool IXNodeFacts.IsNamedTypedPointer => IsLinkTarget && Tree(nameof(IXNodeFacts.IsNamedTypedPointer), TreeIsNamedTypedPointer(), out bool tree) ? tree : Facts.IsNamedTypedPointer;
        string IXNodeFacts.DefineName => IsLinkTarget && Tree(nameof(IXNodeFacts.DefineName), TreeDefineName(), out string tree) ? tree : Facts.DefineName;
        bool IXNodeFacts.DefineHasType => IsLinkTarget && Tree(nameof(IXNodeFacts.DefineHasType), TreeDefineHasType(), out bool tree) ? tree : Facts.DefineHasType;
        bool IXNodeFacts.IsFoxDimensionVariable => IsLinkTarget && Tree(nameof(IXNodeFacts.IsFoxDimensionVariable), TreeIsFoxDimensionVariable(), out bool tree) ? tree : Facts.IsFoxDimensionVariable;
        bool IXNodeFacts.IsMethodDeclaration => IsLinkTarget && Tree(nameof(IXNodeFacts.IsMethodDeclaration), TreeIsMethodDeclaration(), out bool tree) ? tree : Facts.IsMethodDeclaration;
    }
}
