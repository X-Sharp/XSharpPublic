//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#if !VSPARSER
#nullable disable
using System.Collections.Generic;
using Antlr4.Runtime;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.CSharp.Syntax;

namespace LanguageService.CodeAnalysis.XSharp.SyntaxParser
{
    /// <summary>
    /// The form of a VO style cast written in the source.
    /// </summary>
    internal enum XCastForm
    {
        None,
        /// <summary><c>TYPE(_CAST, expr)</c></summary>
        VoCast,
        /// <summary><c>TYPE(expr)</c></summary>
        VoConversion,
    }

    /// <summary>
    /// The questions the compiler asks about the source of a syntax node after the tree transformation (binder, lowering,
    /// symbols, emit). The object behind <c>XNode</c> answers them; downstream code reaches them through <c>XFacts</c> and
    /// never through the type of that object. Each member says what it asks at the source level, so that any tree can answer
    /// it; the implementation for the ANTLR contexts is in XSharpParserRuleContext.Facts.cs.
    /// </summary>
    internal interface IXNodeFacts : IXParseTree
    {
        // ---------------------------------------------------------------- position

        /// <summary>The first token of the node, as the lexer produced it.</summary>
        IToken FirstToken { get; }

        /// <summary>
        /// The node whose position and width a sequence point or a diagnostic span of this node uses: the node itself, or the
        /// enclosing construct for a node that is part of a larger expression or declaration (a variable of a declaration list
        /// keeps its own span, a condition of an IF/CASE block too).
        /// </summary>
        IXNodeFacts SequencePointNode { get; }

        /// <summary>The source text of the node, the tokens concatenated without trivia.</summary>
        string SourceText { get; }

        /// <summary>Is this the root of a script?</summary>
        bool IsScript { get; }

        /// <summary>Is this a DEFINE declaration?</summary>
        bool IsDefine { get; }

        /// <summary>The leading trivia (XML documentation) of the declaration a C# node was generated from.</summary>
        SyntaxTriviaList GetLeadingTrivia(CSharpSyntaxNode parent, CompilationUnitSyntax cu);

        /// <summary>The XML documentation of a generated function class member.</summary>
        SyntaxTriviaList GetFunctionDoc(CSharpSyntaxNode node, CompilationUnitSyntax cu);

        // ---------------------------------------------------------------- member info

        /// <summary>The member data of the declaration this node is, or of the declaration it directly wraps (an entity around a member).</summary>
        MemberData EntityMemberData { get; }

        /// <summary>The member data of the method this node declares, also for a class method or FoxPro class method wrapper.</summary>
        MemberData DeclaredMemberData { get; }

        /// <summary>Does the declared method use the Clipper calling convention? Null when this node declares no member.</summary>
        bool? HasClipperCallingConvention { get; }

        /// <summary>The member data when this node itself is a member declaration, else null.</summary>
        MemberData OwnMemberData { get; }

        /// <summary>The number of formal parameters of the member this node declares.</summary>
        int DeclaredParameterCount { get; }

        /// <summary>The member data of the member that encloses this node (its parent chain, not the node itself).</summary>
        MemberData EnclosingMemberData { get; }

        /// <summary>Marks the member that contains this node (the node itself or an ancestor) as using undeclared variables.</summary>
        void MarkEnclosingMemberHasUndeclared();

        /// <summary>Is this type a FoxPro DEFINE CLASS?</summary>
        bool IsFoxDefineClass { get; }

        /// <summary>
        /// The properties of a FoxPro DEFINE CLASS (this node or the declaration it directly wraps) that are not generated when a base
        /// class already has them; null when this is no DEFINE CLASS.
        /// </summary>
        HashSet<string> FoxInheritableProperties { get; }

        /// <summary>Is this a property with a value (<c>Name = value</c>) of a FoxPro DEFINE CLASS?</summary>
        bool IsFoxClassField { get; }

        // ---------------------------------------------------------------- member access, calls, arguments

        /// <summary>Is this a member access (<c>a.b</c>, <c>a:b</c>, <c>a::b</c>, <c>a.:b</c>)?</summary>
        bool IsMemberAccess { get; }

        /// <summary>The operator token of this member access as written; null when this is no member access.</summary>
        IToken MemberAccessOperator { get; }

        /// <summary>The member name of this member access as written.</summary>
        string MemberAccessNameText { get; }

        /// <summary>The operator of this member access, or of the member access an array element is taken from; else null.</summary>
        IToken MemberAccessOperatorThroughArrayElement { get; }

        /// <summary>The source text of a type or namespace reference written as a member access or a data type; else null.</summary>
        string TypeOrNamespaceText { get; }

        /// <summary>The invoked expression of a method call; else null.</summary>
        IXNodeFacts InvokedExpression { get; }

        /// <summary>The source text of the invoked expression of a method call; else null.</summary>
        string InvokedExpressionText { get; }

        /// <summary>The target of an assignment expression; else null.</summary>
        IXNodeFacts AssignmentLeft { get; }

        /// <summary>The value of an assignment expression; else null.</summary>
        IXNodeFacts AssignmentRight { get; }

        /// <summary>Is this a call (method call or constructor call), or an element access, which can be a method call in FoxPro (<c>o.Item[1]</c>)?</summary>
        bool IsCall { get; }

        /// <summary>Was this call written with REF (@) arguments? False when this is no call.</summary>
        bool CallHasRefArguments { get; }

        /// <summary>Was this method call (also with brackets, in FoxPro) written with REF (@) arguments? False when this is no method call.</summary>
        bool MethodCallHasRefArguments { get; }

        /// <summary>Is this a constructor call (inside its primary expression) written with REF (@) arguments?</summary>
        bool PrimaryCtorCallHasRefArguments { get; }

        /// <summary>Is this a named argument (the argument rule with an optional name and REF/OUT)?</summary>
        bool IsNamedArgument { get; }

        /// <summary>The REF/OUT keyword of a named argument as written; else null.</summary>
        IToken ArgumentRefOutToken { get; }

        // ---------------------------------------------------------------- FoxPro member access

        /// <summary>Is this a FoxPro member access (<c>M.x</c>, <c>alias.field</c>)?</summary>
        bool IsFoxMemberAccess { get; }

        /// <summary>Is this a member access written with a dot?</summary>
        bool IsDotExpression { get; }

        /// <summary>Is this a FoxPro member access with the M. prefix?</summary>
        bool HasMPrefix { get; }

        /// <summary>The work area (left side, upper case) of a FoxPro member access.</summary>
        string FoxAreaName { get; }

        /// <summary>The field name (right side, upper case) of a FoxPro member access.</summary>
        string FoxFieldName { get; }

        /// <summary>Is the left side of this member access SELF written with a dot?</summary>
        bool HasThisReference { get; }

        /// <summary>Is the left side of this member access a plain name?</summary>
        bool FoxReceiverIsSimpleName { get; }

        /// <summary>This node when it is a member access, else its parent when that is one, else null.</summary>
        IXNodeFacts SelfOrParentMemberAccess { get; }

        // ---------------------------------------------------------------- casts

        /// <summary>The VO cast form of this expression: <c>TYPE(_CAST, x)</c>, <c>TYPE(x)</c> or none.</summary>
        XCastForm CastForm { get; }

        /// <summary>Does the node start with <c>__CASTCLASS</c>?</summary>
        bool IsCastClass { get; }

        /// <summary>The VO cast form that encloses this expression up to the enclosing assignment or statement.</summary>
        XCastForm EnclosingCastForm { get; }

        /// <summary>Does this expression or one of its parts contain a cast written in code?</summary>
        bool ContainsCast { get; }

        // ---------------------------------------------------------------- literals and operators

        /// <summary>Is this the literal NULL_PTR?</summary>
        bool IsNullPtrLiteral { get; }

        /// <summary>Is this the literal NIL (not an expression that merely starts with NIL)?</summary>
        bool IsNilLiteral { get; }

        /// <summary>The token of a literal expression, also when it is wrapped in a primary expression; else null.</summary>
        IToken LiteralToken { get; }

        /// <summary>The first token of a primary expression; else null.</summary>
        IToken PrimaryFirstToken { get; }

        /// <summary>Is this a primary expression around an aliased expression?</summary>
        bool IsAliasedPrimary { get; }

        /// <summary>The operator of this binary expression; else null.</summary>
        IToken BinaryOperator { get; }

        /// <summary>This binary expression, or the binary expression that is the body of this codeblock; else null.</summary>
        IXNodeFacts BinaryExpressionInCodeblock { get; }

        /// <summary>This binary expression, the binary body of this codeblock, or the binary expression an array element is taken from.</summary>
        IXNodeFacts BinaryExpressionThroughWrappers { get; }

        /// <summary>The operator of this assignment expression; else null.</summary>
        IToken AssignmentOperator { get; }

        /// <summary>Is this expression the value of a DEFINE?</summary>
        bool IsDefineInitializer { get; }

        // ---------------------------------------------------------------- argument context

        /// <summary>Is this expression directly a (named or unnamed) argument?</summary>
        bool IsDirectArgument { get; }

        /// <summary>Is this expression directly an argument or an operand of an assignment?</summary>
        bool IsDirectArgumentOrAssignmentOperand { get; }

        /// <summary>Is this expression directly an expression of a <c>?</c> / <c>??</c> statement?</summary>
        bool ParentIsQoutStatement { get; }

        /// <summary>Is this a missing (empty) argument?</summary>
        bool IsMissingArgument { get; }

        /// <summary>Is this a real codeblock (not a lambda written with codeblock syntax)?</summary>
        bool IsRealCodeBlock { get; }

        /// <summary>The source text of the codeblock this node is; else null.</summary>
        string CodeBlockSource { get; }

        // ---------------------------------------------------------------- declarations

        /// <summary>Is this a LOCAL variable declaration?</summary>
        bool IsLocalVariableDeclaration { get; }

        /// <summary>Is this a class variable or VO global declaration?</summary>
        bool IsClassVarDeclaration { get; }

        /// <summary>Is this a VOSTRUCT/UNION member declaration?</summary>
        bool IsStructMemberDeclaration { get; }

        /// <summary>The AS/IS keyword of a local, class variable or struct member declaration; else null.</summary>
        IToken DeclarationAsToken { get; }

        /// <summary>The type name of a typed function pointer (<c>AS Name PTR</c>) of a local, class variable or struct member; else null.</summary>
        string TypedPointerTypeName { get; }

        /// <summary>Is the declared type of a local, class variable or struct member a typed function pointer with a name?</summary>
        bool IsNamedTypedPointer { get; }

        /// <summary>The name of a DEFINE.</summary>
        string DefineName { get; }

        /// <summary>Was the DEFINE declared with an AS type?</summary>
        bool DefineHasType { get; }

        /// <summary>Is this a FoxPro DIMENSION/DECLARE variable?</summary>
        bool IsFoxDimensionVariable { get; }

        /// <summary>Is this a METHOD/ACCESS/ASSIGN declaration (the rule properties are generated from)?</summary>
        bool IsMethodDeclaration { get; }
    }
}
#endif
