//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable
using System.Collections.Generic;
using Antlr4.Runtime;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis;
using Green = XSharp.Syntax.InternalSyntax;
using RedSyntax = XSharp.Syntax;

namespace XSharp.Syntax.Bridge
{
    /// <summary>
    /// The cast, literal, operator and declaration facts of a side object, from the new tree: which rule the context is (read off the
    /// node and the role), its operator, literal and declaration tokens, the casts its tokens contain and the casts and assignments
    /// that enclose it. What needs the red tree is computed once, when the bridge has built the tree (<see cref="ComputeSpans"/>, on the
    /// parsing thread); the facts only read it.
    /// </summary>
    /// <remarks>
    /// The bridge builds some rules without an origin, so no side object answers for them: <c>primaryExpression</c> (the plain
    /// wrapper around a primary), <c>localvar</c> and <c>classvar</c>. The facts that only these contexts answer other than with
    /// false, null or <see cref="XCastForm.None"/> (<c>CastForm</c>, <c>PrimaryFirstToken</c>, <c>IsAliasedPrimary</c>,
    /// <c>IsLocalVariableDeclaration</c>, <c>IsClassVarDeclaration</c>) have that constant answer for every side object.
    /// </remarks>
    internal sealed partial class XsNode
    {
        /// <summary>The cast rule of the context, for <c>ContainsCast</c> and <c>EnclosingCastForm</c>.</summary>
        private enum CastKind : byte
        {
            None,
            VoCast,             // voCastExpression: TYPE(_CAST, x), __CASTCLASS(TYPE, x)
            VoConversion,       // voConversionExpression: TYPE(x)
            TypeCast,           // typeCast: (TYPE) x
        }

        /// <summary>The parts of the context the facts of this group read, computed when the tree is bridged.</summary>
        private sealed class OperatorParts
        {
            internal IToken Operator;               // the operator of a binary expression or an assignment
            internal object Binary;                 // the binary expression of a codeblock body or an array element (else null)
            internal IToken AsToken;                // AS or IS of a VOSTRUCT member
            internal string PointerTypeName;        // the type name of a typed pointer of a VOSTRUCT member
            internal bool NamedPointer;             // that type name is a name (not a native type)
            internal string DefineName;
            internal bool DefineHasType;
        }

        private CastKind _castKind;
        private bool _containsCast;
        private OperatorParts _operatorParts;

        /// <summary>
        /// The side object of the nearest enclosing context that has one (<see cref="ContextBridge.LinkEnclosing"/>); null at the root.
        /// The same as <see cref="Parent"/> when the enclosing context has a side object.
        /// </summary>
        internal XsNode Enclosing { get; private set; }

        /// <summary>Links this side object to the side object of the nearest enclosing context that has one.</summary>
        internal void LinkEnclosing(XsNode enclosing) => Enclosing = enclosing;

        // ---------------------------------------------------------------- computed when the tree is bridged

        /// <summary>The cast rule of the context: from the node and the role (the cast form the bridge builds for an invocation).</summary>
        private CastKind ClassifyCast()
        {
            if (Role != XsRole.Node)
            {
                return CastKind.None;
            }
            switch (Origin.Green)
            {
                case Green.CastExpressionSyntax:
                    return CastKind.TypeCast;
                case Green.InvocationExpressionSyntax inv:
                    switch (ContextBridge.CastFormOf(inv, Origin.Table.Dialect))
                    {
                        case XCastForm.VoCast:
                            return CastKind.VoCast;
                        case XCastForm.VoConversion:
                            return CastKind.VoConversion;
                    }
                    break;
            }
            return CastKind.None;
        }

        /// <summary>The parts of the context; the rules of all side objects are known.</summary>
        private void ComputeOperatorParts()
        {
            switch (Origin.Green)
            {
                case Green.BinaryExpressionSyntax when IsBinary:
                    _operatorParts = new OperatorParts { Operator = Origin.Token(Origin.Red<RedSyntax.BinaryExpressionSyntax>().OperatorToken) };
                    return;
                case Green.AssignmentExpressionSyntax when _shape == Shape.Assignment:
                    _operatorParts = new OperatorParts { Operator = Origin.Token(Origin.Red<RedSyntax.AssignmentExpressionSyntax>().OperatorToken) };
                    return;
                case Green.VoStructMemberDeclarationSyntax when IsOwnNode:
                    {
                        var m = Origin.Red<RedSyntax.VoStructMemberDeclarationSyntax>();
                        var parts = new OperatorParts { AsToken = Origin.Token(m.AsKeyword) };
                        if (m.Type is RedSyntax.PointerTypeSyntax p)
                        {
                            // ptrDatatype: TypeName=typeName PTR; the typeName has a Name unless it is a native or xBase type
                            parts.PointerTypeName = StreamText(Origin.OrdinalAt(p.ElementType.FullSpan.Start), Origin.OrdinalAt(p.ElementType.FullSpan.End));
                            parts.NamedPointer = p.ElementType is RedSyntax.NameSyntax;
                        }
                        _operatorParts = parts;
                        return;
                    }
                case Green.DefineDeclarationSyntax when IsOwnNode:
                    {
                        var d = Origin.Red<RedSyntax.DefineDeclarationSyntax>();
                        _operatorParts = new OperatorParts { DefineName = Origin.Token(d.Identifier).Text, DefineHasType = Present(d.AsKeyword) };
                        return;
                    }
            }
            if (Role == XsRole.Code)
            {
                _operatorParts = new OperatorParts { Binary = CodeBinary() };
            }
            else if (_shape == Shape.ArrayElement)
            {
                var e = Origin.Red<RedSyntax.ArgumentSyntax>().Expression;
                _operatorParts = new OperatorParts { Binary = e == null ? null : BinaryAt(e) };
            }
        }

        /// <summary>
        /// <c>codeblockCode: Expr=expression? | eos StmtBlk=statementBlock | ExprList=codeblockExprList</c> of a codeblock, lambda,
        /// anonymous method or macro: the binary expression that is its only expression (<c>Expr</c>); else null.
        /// </summary>
        private object CodeBinary()
        {
            SeparatedSyntaxList<RedSyntax.ExpressionSyntax> exprs;
            bool block;
            switch (Origin.Red<SyntaxNode>())
            {
                case RedSyntax.CodeblockExpressionSyntax cb:
                    (exprs, block) = (cb.Expressions, cb.Block != null || Present(cb.Eos));
                    break;
                case RedSyntax.LambdaExpressionSyntax lam:
                    (exprs, block) = (lam.Expressions, lam.Block != null || Present(lam.Eos));
                    break;
                case RedSyntax.AnonymousMethodExpressionSyntax am:
                    (exprs, block) = (am.Expressions, am.Block != null || Present(am.Eos));
                    break;
                case RedSyntax.MacroScriptSyntax macro:
                    (exprs, block) = (macro.Expressions, false);
                    break;
                default:
                    return Unanswered;
            }
            return !block && exprs.Count == 1 && exprs.SeparatorCount == 0 ? BinaryAt(exprs[0]) : null;
        }

        /// <summary>The binary expression context of an expression node (its side object), null when the expression is no binary expression.</summary>
        private object BinaryAt(RedSyntax.ExpressionSyntax e)
            => e.Green is Green.BinaryExpressionSyntax b && b.OperatorToken.RawKind != XSharpLexer.ALIAS
                ? ContextAt(b, Origin.OrdinalAt(e.FullSpan.Start))
                : null;

        /// <summary>
        /// Does the context contain a cast (itself or a context below it)? The contexts are nested by their stream tokens: a cast is
        /// below a context with tokens when its tokens are among the context's (a cast always has tokens of its own around its
        /// operand, so it is never a context with the same tokens above it).
        /// </summary>
        private static void ComputeContainsCast(List<XsNode> all)
        {
            var casts = all.FindAll(n => n._castKind != CastKind.None && n._end > n._first);
            if (casts.Count == 0)
            {
                return;
            }
            casts.Sort((a, b) => a._first.CompareTo(b._first));
            foreach (var n in all)
            {
                if (n._end <= n._first)
                {
                    continue;
                }
                // the first cast that starts at or after the context's first token
                int low = 0, high = casts.Count;
                while (low < high)
                {
                    int mid = (low + high) / 2;
                    if (casts[mid]._first < n._first)
                    {
                        low = mid + 1;
                    }
                    else
                    {
                        high = mid;
                    }
                }
                for (int i = low; i < casts.Count && casts[i]._first < n._end; i++)
                {
                    if (casts[i]._end <= n._end)
                    {
                        n._containsCast = true;
                        break;
                    }
                }
            }
        }

        // ---------------------------------------------------------------- casts

        /// <summary>A <c>primaryExpression</c> around a VO cast or conversion: the bridge builds it without a side object.</summary>
        private object TreeCastForm() => XCastForm.None;

        private object TreeIsCastClass() => StartToken.Type == XSharpLexer.CASTCLASS;

        /// <summary>
        /// The walk of the context answer, over the enclosing side objects: up to the first assignment, VO cast or VO conversion (this
        /// context included), or a statement above. The contexts the walk passes without a side object are none of these: the bridge
        /// builds every statement, VO cast and conversion with an origin, and its only assignment without one (of a plain FOR) is
        /// below the FOR statement, where the walk ends as well.
        /// </summary>
        private object TreeEnclosingCastForm()
        {
            var node = this;
            while (node != null)
            {
                if (node._shape == Shape.Assignment)
                {
                    break;
                }
                switch (node._castKind)
                {
                    case CastKind.VoCast:
                        return XCastForm.VoCast;
                    case CastKind.VoConversion:
                        return XCastForm.VoConversion;
                }
                node = node.Enclosing;
                if (node != null && IsStatement(node))
                {
                    break;
                }
            }
            return XCastForm.None;
        }

        private object TreeContainsCast() => _containsCast;

        // ---------------------------------------------------------------- literals and operators

        private object TreeIsNullPtrLiteral() => IsSingleLiteral(XSharpLexer.NULL_PTR);

        private object TreeIsNilLiteral() => IsSingleLiteral(XSharpLexer.NIL);

        /// <summary>
        /// The context answer: the context starts with the literal and has one child. That is a <c>literalExpression</c> or
        /// <c>literalValue</c>, or a rule around a single expression (<c>namedArgument</c> without a name and REF/OUT: it starts with the
        /// literal; <c>unnamedArgument</c>, <c>arrayElement</c>, <c>codeblockCode</c> with an expression or an expression list), or an
        /// argument list with one argument (more arguments have commas between them). The rules of the binary expression, the
        /// assignment, the member access, the call and the statement have more children. Any other rule that starts with the literal
        /// stays with the context: in the corpus only the argument list of a constructor chain (<c>SUPER(NIL)</c>), which the bridge
        /// registers without a role of its own.
        /// </summary>
        private object IsSingleLiteral(int type)
        {
            if (StartToken.Type != type)
            {
                return false;
            }
            if ((Origin.Green is Green.LiteralExpressionSyntax && (Role == XsRole.Node || Role == XsRole.Value))
                || Role == XsRole.Code || _shape == Shape.NamedArgument || _shape == Shape.UnnamedArgument || _shape == Shape.ArrayElement)
            {
                return true;
            }
            if (Role == XsRole.CallArguments || Role == XsRole.DoArguments || Role == XsRole.Arguments)
            {
                // argumentList, bracketedArgumentList: built from the list of arguments, which is the argument itself when there is one
                return !Origin.Green.IsList;
            }
            if (IsBinary || _shape == Shape.Assignment || _shape == Shape.AccessMember || IsCallShape || IsStatement(this))
            {
                return false;
            }
            return Unanswered;
        }

        /// <summary>The token of a <c>literalExpression</c> (the node's role; its <c>literalValue</c> has the value role).</summary>
        private object TreeLiteralToken() => Role == XsRole.Node && Origin.Green is Green.LiteralExpressionSyntax ? Origin.FirstToken : null;

        /// <summary>A <c>primaryExpression</c>: the bridge builds it without a side object.</summary>
        private object TreePrimaryFirstToken() => null;

        /// <summary>A <c>primaryExpression</c>: the bridge builds it without a side object.</summary>
        private object TreeIsAliasedPrimary() => false;

        /// <summary>A <c>binaryExpression</c>: a binary node other than the alias operator (<c>aliasedExpression</c>).</summary>
        private bool IsBinary => Role == XsRole.Node && Origin.Green is Green.BinaryExpressionSyntax b && b.OperatorToken.RawKind != XSharpLexer.ALIAS;

        private object TreeBinaryOperator() => IsBinary ? _operatorParts.Operator : null;

        private object TreeBinaryExpressionInCodeblock() => Role == XsRole.Code ? _operatorParts.Binary : IsBinary ? this : null;

        private object TreeBinaryExpressionThroughWrappers()
            => _shape == Shape.ArrayElement || Role == XsRole.Code ? _operatorParts.Binary : IsBinary ? this : null;

        private object TreeAssignmentOperator() => _shape == Shape.Assignment ? _operatorParts.Operator : null;

        /// <summary>A part of a DEFINE: its modifiers, name, value or type (a DEFINE always has a side object).</summary>
        private object TreeIsDefineInitializer() => Parent != null && (bool)Parent.TreeIsDefine();

        // ---------------------------------------------------------------- declarations

        /// <summary>The context built from the node itself (not a part keyed by another token, such as the calling convention of a method).</summary>
        private bool IsOwnNode => Role == XsRole.Node && !KeyedByOtherToken;

        /// <summary>A <c>localvar</c>: the bridge builds it without a side object.</summary>
        private object TreeIsLocalVariableDeclaration() => false;

        /// <summary>A <c>classvar</c>: the bridge builds it without a side object.</summary>
        private object TreeIsClassVarDeclaration() => false;

        private bool IsStructMember => IsOwnNode && Origin.Green is Green.VoStructMemberDeclarationSyntax;

        private object TreeIsStructMemberDeclaration() => IsStructMember;

        /// <summary>The AS or IS of a VOSTRUCT member (a <c>localvar</c> or <c>classvar</c> has no side object).</summary>
        private object TreeDeclarationAsToken() => IsStructMember ? _operatorParts.AsToken : null;

        private object TreeTypedPointerTypeName() => IsStructMember ? _operatorParts.PointerTypeName : null;

        private object TreeIsNamedTypedPointer() => IsStructMember && _operatorParts.NamedPointer;

        /// <summary>The context answer casts to a DEFINE: the tree answers for DEFINEs only.</summary>
        private object TreeDefineName() => (bool)TreeIsDefine() ? _operatorParts.DefineName : Unanswered;

        private object TreeDefineHasType() => (bool)TreeIsDefine() ? _operatorParts.DefineHasType : Unanswered;

        private object TreeIsFoxDimensionVariable() => IsOwnNode && Origin.Green is Green.FoxDimVarSyntax;

        /// <summary>A <c>method</c> (the class member around it has the member role).</summary>
        private object TreeIsMethodDeclaration() => IsOwnNode && Origin.Green is Green.MethodDeclarationSyntax;
    }
}
