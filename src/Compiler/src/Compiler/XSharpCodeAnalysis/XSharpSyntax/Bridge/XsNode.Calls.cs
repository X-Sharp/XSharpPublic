//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable
using System.Collections.Generic;
using System.Text;
using Antlr4.Runtime;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using Green = XSharp.Syntax.InternalSyntax;
using RedSyntax = XSharp.Syntax;

namespace XSharp.Syntax.Bridge
{
    /// <summary>
    /// A rule the bridge builds without an origin (no node of its own in the new tree) that the facts of the side objects directly
    /// in it read (<see cref="XsNode.UnderBareParent"/>).
    /// </summary>
    internal enum XsBareParent : byte
    {
        None,

        /// <summary>The <c>accessMember</c> of a qualified generic name used as an expression (<c>A.B&lt;T&gt;</c>).</summary>
        AccessMember,

        /// <summary>The <c>assignmentExpression</c> of a FOR statement without LOCAL or VAR (<c>FOR i := 1</c>).</summary>
        Assignment,
    }

    /// <summary>
    /// The member access, call and argument facts of a side object, from the new tree: which rule the context is (read off the node,
    /// the role and the enclosing side object), and its parts (the operator, the receiver and name texts, the callee, the operands,
    /// the REF and OUT markers, the codeblock source). All of it is computed once, when the bridge has built the tree
    /// (<see cref="ComputeSpans"/>, on the parsing thread); the facts only read it.
    /// </summary>
    internal sealed partial class XsNode
    {
        /// <summary>The rule of the context, for the facts of this group.</summary>
        private enum Shape : byte
        {
            None,
            AccessMember,       // accessMember (not the late or WITH forms, not bound)
            MethodCall,         // methodCall
            BoundMethodCall,    // boundMethodCall (below a conditional access)
            CtorCall,           // ctorCall (not a delegateCtorCall)
            ArrayAccess,        // arrayAccess (a method call in FoxPro when the member is a method)
            Do,                 // doStmt
            Assignment,         // assignmentExpression
            Qout,               // qoutStmt (? and ??)
            NamedArgument,      // namedArgument of an argumentList
            UnnamedArgument,    // unnamedArgument of a bracketedArgumentList
            ArrayElement,       // arrayElement of a literalArray
        }

        /// <summary>The parts of the context the facts read, computed when the tree is bridged.</summary>
        private sealed class Parts
        {
            internal IToken Op;                 // the member access operator
            internal string ReceiverText;       // the text of the receiver, null without one (in a WITH block)
            internal string NameText;           // the text of the member name
            internal bool ThisReference;        // SELF. or THIS.
            internal bool ReceiverIsName;       // the receiver is a nameExpression
            internal bool Fox;                  // the FoxPro transformation marks the member access (M., a field of a cursor)
            internal bool RefMarker;            // a REF, OUT, IN or @ argument, or DO WITH: the transformation decides
            internal object Invoked = Unanswered;   // the callee's context
            internal string InvokedText;
            internal object Left = Unanswered;      // the assignment's operands
            internal object Right = Unanswered;
            internal IToken RefOut;             // REF, OUT or IN of a namedArgument
            internal bool Missing;              // an omitted namedArgument
            internal IToken ElementOp;          // the member access operator of an arrayElement's expression
            internal bool RealCodeBlock;
            internal string CodeBlockSource;
        }

        private Shape _shape;
        private Parts _parts;
        private XsBareParent _bareParent;
        private bool _shapeKnown;

        /// <summary>The bridge built the enclosing context without an origin: <paramref name="kind"/> says which rule it is.</summary>
        internal void UnderBareParent(XsBareParent kind) => _bareParent = kind;

        /// <summary>Are the facts of this group computed (by <see cref="ComputeSpans"/>)?</summary>
        internal bool ShapeKnown => _shapeKnown;

        // ---------------------------------------------------------------- computed when the tree is bridged

        /// <summary>The rule of the context, from the node, the role and the enclosing side object (its node and role).</summary>
        private Shape Classify()
        {
            var green = Origin.Green;
            if (green is Green.ArgumentSyntax)
            {
                return Role == XsRole.Node ? ArgumentShape() : Shape.None;
            }
            if (Role != XsRole.Node)
            {
                return Shape.None;
            }
            switch (green)
            {
                case Green.MemberAccessExpressionSyntax m:
                    // not a type written as a member access (XsRole.Datatype), not accessMemberLate, accessMemberWith or a GLOBAL:: type
                    return !IsBound(m) && ContextBridge.IsAccessMember(m) ? Shape.AccessMember : Shape.None;
                case Green.ImplicitMemberAccessExpressionSyntax im:
                    return ContextBridge.IsAccessMember(im) ? Shape.AccessMember : Shape.None;
                case Green.InvocationExpressionSyntax inv:
                    // not DEFAULT, TYPEOF, IIF, a cast, a conversion or an intrinsic (ContextBridge.Invocation)
                    return IsBound(inv) ? Shape.BoundMethodCall : ContextBridge.IsMethodCall(inv, Origin.Table.Dialect) ? Shape.MethodCall : Shape.None;
                case Green.ObjectCreationExpressionSyntax oc:
                    return ContextBridge.IsDelegateCtor(oc, out _) ? Shape.None : Shape.CtorCall;
                case Green.ElementAccessExpressionSyntax ea:
                    // not the ranks of a type written as an element access (TYPEOF(BYTE[]))
                    return IsBound(ea) || ContextBridge.IsRankAccess(ea) ? Shape.None : Shape.ArrayAccess;
                case Green.DoStatementSyntax:
                    return Shape.Do;
                case Green.AssignmentExpressionSyntax:
                    return Shape.Assignment;
                case Green.QoutStatementSyntax:
                    return Shape.Qout;
            }
            return Shape.None;
        }

        /// <summary>
        /// An argument node: an element of a literal array, or an argument in the side object of its list (the list's node is the
        /// argument itself when the list has one): an <c>unnamedArgument</c> in brackets, else a <c>namedArgument</c>.
        /// </summary>
        private Shape ArgumentShape()
        {
            var list = Parent;
            if (list == null)
            {
                // a list without an origin of its own around a single argument has the argument's node
                return Shape.None;
            }
            if (list.Origin.Green is Green.LiteralArrayExpressionSyntax)
            {
                return Shape.ArrayElement;
            }
            if (!list.Origin.Green.IsList && !SameNode(list, this))
            {
                return Shape.None;
            }
            // the list of an element access is registered with its own role, the list of an element binding (a?[i]) is not
            // registered: it follows the bracket
            bool bracketed = list.Role == XsRole.Arguments
                || (list.Role == XsRole.Node && list.Origin.Ordinal > 0 && Origin.StreamToken(list.Origin.Ordinal - 1).Type == XSharpLexer.LBRKT);
            return bracketed ? Shape.UnnamedArgument : Shape.NamedArgument;
        }

        /// <summary>The parts of the context; the rules of the enclosing side objects are known.</summary>
        private void ComputeParts(CSharpParseOptions options, IList<PragmaOption> pragmaOptions)
        {
            switch (_shape)
            {
                case Shape.AccessMember:
                    AccessMemberParts(options, pragmaOptions);
                    break;
                case Shape.MethodCall:
                case Shape.BoundMethodCall:
                case Shape.CtorCall:
                case Shape.ArrayAccess:
                case Shape.Do:
                    CallParts();
                    break;
                case Shape.Assignment:
                    {
                        var a = Origin.Red<RedSyntax.AssignmentExpressionSyntax>();
                        _parts = new Parts
                        {
                            Left = ContextAt(a.Left.Green, Origin.Ordinal),
                            Right = ContextAt(a.Right.Green, Origin.OrdinalAt(a.Right.FullSpan.Start)),
                        };
                        break;
                    }
                case Shape.NamedArgument:
                    _parts = new Parts
                    {
                        RefOut = Origin.Token(Origin.Red<RedSyntax.ArgumentSyntax>().RefKindKeyword),
                        // ANTLR's namedArgument without tokens (an omitted argument)
                        Missing = Origin.End == Origin.Ordinal,
                    };
                    break;
                case Shape.ArrayElement:
                    ArrayElementParts();
                    break;
                case Shape.None when Role == XsRole.Node || Role == XsRole.Value || Role == XsRole.Code:
                    // codeblockExpression, codeblock, codeblockCode
                    if (Origin.Green is Green.CodeblockExpressionSyntax || Origin.Green is Green.LambdaExpressionSyntax)
                    {
                        _parts = new Parts();
                        CodeBlockParts((Green.ExpressionSyntax)Origin.Green, Origin.Ordinal, Origin.End);
                    }
                    break;
            }
        }

        /// <summary>
        /// <c>Expr=expression Op=(DOT|COLON|...) Name=simpleName</c>, or <c>Op Name</c> in a WITH block: the texts of the receiver and the
        /// name, and the flags the FoxPro transformation sets (<c>XSharpTreeTransformationFox.EnterAccessMember</c> and
        /// <c>PutAccessMember</c>).
        /// </summary>
        private void AccessMemberParts(CSharpParseOptions options, IList<PragmaOption> pragmaOptions)
        {
            SyntaxToken op;
            Green.ExpressionSyntax receiver = null;
            if (Origin.Green is Green.MemberAccessExpressionSyntax m)
            {
                op = Origin.Red<RedSyntax.MemberAccessExpressionSyntax>().OperatorToken;
                receiver = m.Expression;
            }
            else
            {
                op = Origin.Red<RedSyntax.ImplicitMemberAccessExpressionSyntax>().OperatorToken;
            }
            int opAt = Origin.OrdinalAt(op.FullSpan.Start);
            var parts = new Parts
            {
                Op = Origin.StreamToken(opAt),
                ReceiverText = receiver == null ? null : StreamText(Origin.Ordinal, opAt),
                NameText = StreamText(Origin.OrdinalAt(op.FullSpan.End), Origin.End),
            };
            bool dot = parts.Op.Type == XSharpLexer.DOT;
            parts.ThisReference = dot && receiver != null && opAt - Origin.Ordinal == 1 && Origin.StreamToken(Origin.Ordinal).Type == XSharpLexer.SELF;
            parts.ReceiverIsName = receiver != null && ContextBridge.IsNameExpression(receiver, options.Dialect);
            // the FoxPro transformation (used for the FoxPro dialect only): a dot member access that is not called, with M. or
            // with cursor support (/fox3)
            if (options.Dialect == XSharpDialect.FoxPro && receiver != null && dot && Parent?._shape != Shape.MethodCall)
            {
                parts.Fox = parts.ReceiverText.ToUpperInvariant() == "M"
                    || options.HasOption2(CompilerOption.FoxCursorSupport, (XSharpToken)Origin.StreamToken(_first), pragmaOptions);
            }
            _parts = parts;
        }

        /// <summary>
        /// The callee of a method call, and whether an argument is marked REF, OUT, IN or @ (or a DO has WITH): then the transformation
        /// decides whether the call passes arguments by reference (an intrinsic it generates instead, the /vo7 option for @, a DO
        /// argument that is a name).
        /// </summary>
        private void CallParts()
        {
            var parts = new Parts();
            switch (Origin.Green)
            {
                case Green.InvocationExpressionSyntax inv:
                    parts.RefMarker = HasRefMarker(inv.Arguments);
                    if (_shape == Shape.MethodCall)
                    {
                        var red = Origin.Red<RedSyntax.InvocationExpressionSyntax>();
                        parts.Invoked = ContextAt(inv.Expression, Origin.Ordinal);
                        parts.InvokedText = StreamText(Origin.Ordinal, Origin.OrdinalAt(red.OpenParenToken.FullSpan.Start));
                    }
                    break;
                case Green.ObjectCreationExpressionSyntax oc:
                    parts.RefMarker = HasRefMarker(oc.Arguments);
                    break;
                case Green.ElementAccessExpressionSyntax ea:
                    parts.RefMarker = HasRefMarker(ea.Arguments);
                    break;
                case Green.DoStatementSyntax d:
                    parts.RefMarker = Present(d.WithKeyword);
                    break;
            }
            _parts = parts;
        }

        private static bool HasRefMarker(Microsoft.CodeAnalysis.Syntax.InternalSyntax.SeparatedSyntaxList<Green.ArgumentSyntax> args)
        {
            for (int i = 0; i < args.Count; i++)
            {
                var a = args[i];
                if (Present(a.RefKindKeyword) || (a.Expression is Green.UnaryExpressionSyntax u && u.OperatorToken.RawKind == XSharpLexer.ADDROF))
                {
                    return true;
                }
            }
            return false;
        }

        /// <summary>The element's expression: the operator of a member access, a codeblock.</summary>
        private void ArrayElementParts()
        {
            var parts = new Parts();
            _parts = parts;
            var e = Origin.Red<RedSyntax.ArgumentSyntax>().Expression;
            switch (e)
            {
                case RedSyntax.MemberAccessExpressionSyntax m when !IsBound((Green.ExpressionSyntax)m.Green) && ContextBridge.IsAccessMember((Green.MemberAccessExpressionSyntax)m.Green):
                    parts.ElementOp = Origin.Token(m.OperatorToken);
                    break;
                case RedSyntax.ImplicitMemberAccessExpressionSyntax im when ContextBridge.IsAccessMember((Green.ImplicitMemberAccessExpressionSyntax)im.Green):
                    parts.ElementOp = Origin.Token(im.OperatorToken);
                    break;
                case RedSyntax.QualifiedNameSyntax q:
                    // a qualified generic name: an accessMember without an origin
                    parts.ElementOp = Origin.Token(q.DotToken);
                    break;
                case RedSyntax.CodeblockExpressionSyntax or RedSyntax.LambdaExpressionSyntax:
                    CodeBlockParts((Green.ExpressionSyntax)e.Green, Origin.OrdinalAt(e.FullSpan.Start), Origin.OrdinalAt(e.FullSpan.End));
                    break;
            }
        }

        /// <summary>
        /// A codeblock (<c>{|a| ...}</c>, <c>{|| ...}</c>) is one without an arrow and without typed parameters; its source is the text of
        /// its tokens with their leading trivia (<c>XSharpParserRuleContext.SourceText</c>). A lambda has no source.
        /// </summary>
        private void CodeBlockParts(Green.ExpressionSyntax e, int first, int end)
        {
            if (e is Green.CodeblockExpressionSyntax cb && !Present(cb.ArrowToken))
            {
                bool typed = false;
                for (int i = 0; i < cb.Parameters.Count; i++)
                {
                    typed |= cb.Parameters[i].Type != null;
                }
                _parts.RealCodeBlock = !typed;
                var tokens = new List<IToken>(end - first);
                for (int i = first; i < end; i++)
                {
                    tokens.Add(Origin.StreamToken(i));
                }
                _parts.CodeBlockSource = XSharpParserRuleContext.TokensText(tokens);
            }
        }

        /// <summary>The context of a child node (its side object when it has one), <see cref="Unanswered"/> when there is none.</summary>
        private object ContextAt(GreenNode child, int ordinal)
        {
            var context = Origin.Table.TryContext(child, ordinal, XsRole.Node);
            return context == null ? Unanswered : (object)context.XsNode ?? context;
        }

        /// <summary>The text of stream tokens, without trivia (ANTLR's <c>GetText</c>).</summary>
        private string StreamText(int first, int end)
        {
            var text = new StringBuilder();
            for (int i = first; i < end; i++)
            {
                text.Append(Origin.StreamToken(i).Text);
            }
            return text.ToString();
        }

        // ---------------------------------------------------------------- member access, calls, arguments

        private bool IsAccessMember => _shape == Shape.AccessMember;

        private object TreeIsMemberAccess() => IsAccessMember;

        private object TreeMemberAccessOperator() => IsAccessMember ? _parts.Op : null;

        /// <summary>The context answer casts to an access member: the tree answers for access members only.</summary>
        private object TreeMemberAccessNameText() => IsAccessMember ? _parts.NameText : Unanswered;

        private object TreeMemberAccessOperatorThroughArrayElement()
            => IsAccessMember ? _parts.Op : _shape == Shape.ArrayElement ? _parts.ElementOp : null;

        /// <summary>The text of an access member or a datatype.</summary>
        private object TreeTypeOrNamespaceText() => IsAccessMember || Role == XsRole.Datatype ? TreeSourceText() : null;

        private object TreeInvokedExpression() => _shape == Shape.MethodCall ? _parts.Invoked : null;

        private object TreeInvokedExpressionText() => _shape == Shape.MethodCall ? _parts.InvokedText : null;

        private object TreeAssignmentLeft() => _shape == Shape.Assignment ? _parts.Left : null;

        private object TreeAssignmentRight() => _shape == Shape.Assignment ? _parts.Right : null;

        private bool IsCallShape => _shape == Shape.MethodCall || _shape == Shape.BoundMethodCall || _shape == Shape.CtorCall
            || _shape == Shape.ArrayAccess || _shape == Shape.Do;

        private object TreeIsCall() => IsCallShape;

        /// <summary>Set by the transformation: false without a REF, OUT, IN or @ argument; with one the context answers.</summary>
        private object TreeCallHasRefArguments() => !IsCallShape ? false : _parts.RefMarker ? Unanswered : false;

        private object TreeMethodCallHasRefArguments() => _shape != Shape.MethodCall && _shape != Shape.ArrayAccess ? false : _parts.RefMarker ? Unanswered : false;

        /// <summary>
        /// Set by the transformation on a call (DO WITH) that passes an argument by reference: written through to the context, which
        /// answers <c>CallHasRefArguments</c> then (see <see cref="TreeCallHasRefArguments"/>).
        /// </summary>
        internal void MarkHasRefArguments() => ((XSharpParser.ICallContext)Context).HasRefArguments = true;

        /// <summary>A <c>primaryExpression</c> is a plain wrapper without a side object (<c>ContextBridge.Primary</c>).</summary>
        private object TreePrimaryCtorCallHasRefArguments() => false;

        private object TreeIsNamedArgument() => _shape == Shape.NamedArgument;

        private object TreeArgumentRefOutToken() => _shape == Shape.NamedArgument ? _parts.RefOut : null;

        // ---------------------------------------------------------------- FoxPro member access

        private object TreeIsFoxMemberAccess() => IsAccessMember && _parts.Fox;

        private object TreeIsDotExpression() => IsAccessMember && _parts.Op.Type == XSharpLexer.DOT;

        /// <summary>The FoxPro transformation marks M. when it marks the member access.</summary>
        private object TreeHasMPrefix() => IsAccessMember && _parts.Fox && _parts.ReceiverText.ToUpperInvariant() == "M";

        private object TreeFoxAreaName() => IsAccessMember ? _parts.ReceiverText?.ToUpperInvariant() ?? "" : Unanswered;

        private object TreeFoxFieldName() => IsAccessMember ? _parts.NameText.ToUpperInvariant() : Unanswered;

        private object TreeHasThisReference() => IsAccessMember ? _parts.ThisReference : Unanswered;

        private object TreeFoxReceiverIsSimpleName() => IsAccessMember ? _parts.ReceiverIsName : Unanswered;

        /// <summary>
        /// The access member itself, or the enclosing one. An enclosing access member without an origin (a qualified generic name)
        /// has no side object to answer with: the context answers.
        /// </summary>
        private object TreeSelfOrParentMemberAccess()
        {
            if (IsAccessMember)
            {
                return this;
            }
            if (Parent != null)
            {
                return Parent.IsAccessMember ? Parent : null;
            }
            return _bareParent == XsBareParent.AccessMember ? Unanswered : null;
        }

        // ---------------------------------------------------------------- argument context

        private bool ParentIsArgument => Parent != null && (Parent._shape == Shape.NamedArgument || Parent._shape == Shape.UnnamedArgument);

        private object TreeIsDirectArgument() => ParentIsArgument;

        private object TreeIsDirectArgumentOrAssignmentOperand()
            => ParentIsArgument || Parent?._shape == Shape.Assignment || _bareParent == XsBareParent.Assignment;

        private object TreeParentIsQoutStatement() => Parent?._shape == Shape.Qout;

        private object TreeIsMissingArgument() => _shape == Shape.NamedArgument && _parts.Missing;

        private object TreeIsRealCodeBlock() => _parts?.RealCodeBlock ?? false;

        private object TreeCodeBlockSource() => _parts?.CodeBlockSource;
    }
}
