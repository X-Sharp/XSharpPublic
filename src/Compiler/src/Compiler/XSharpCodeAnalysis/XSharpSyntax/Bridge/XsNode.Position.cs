//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Text;
using Antlr4.Runtime;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using Green = XSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.Bridge
{
    /// <summary>
    /// The position facts of a side object, from the new tree: the stream tokens its context spans (the context's <c>Start</c>
    /// and <c>Stop</c>), read off the node, the role and the key the side object is registered with; the state the
    /// transformation sets (a sequence point, a moved first or last token); and the enclosing side object.
    /// </summary>
    internal sealed partial class XsNode
    {
        // ---------------------------------------------------------------- nesting and key

        /// <summary>The side object of the enclosing context; null when that context has none.</summary>
        internal XsNode Parent { get; private set; }

        /// <summary>Is the enclosing context one without a side object?</summary>
        internal bool ParentHasNoSideObject { get; private set; }

        /// <summary>
        /// The enclosing context is a rule the bridge builds around this node's context without a node of its own and that takes no
        /// sequence point: the <c>primaryExpression</c> around a primary, the <c>entity</c> around a declaration
        /// (<c>ContextBridge.PlainWrapper</c>).
        /// </summary>
        private bool _inPlainWrapper;

        /// <summary>Links this side object to the one of the enclosing context (<paramref name="parent"/>), when the bridge nests the contexts.</summary>
        internal void LinkParent(XSharpParserRuleContext parent)
        {
            Parent = parent?.XsNode;
            ParentHasNoSideObject = parent != null && parent.XsNode == null;
            LinkWrapper();
        }

        /// <summary>The bridge wrapped this node's context in a plain wrapper rule (<see cref="_inPlainWrapper"/>).</summary>
        internal void InPlainWrapper() => _inPlainWrapper = true;

        private bool _registered;
        private GreenNode _keyNode;
        private int _keyOrdinal;

        /// <summary>
        /// Records the key the bridge registers the context with (<see cref="XsLowerTable.Register"/>): the first registration
        /// gives the role and the key, a later one of the same context (by its caller, with the plain role) keeps them.
        /// </summary>
        internal void Register(GreenNode node, int ordinal, XsRole role)
        {
            if (!_registered)
            {
                _registered = true;
                _keyNode = node;
                _keyOrdinal = ordinal;
                Role = role;
                Registered(node, ordinal, role);
            }
        }

        /// <summary>Is the context registered (<see cref="Register"/>)?</summary>
        internal bool IsRegistered => _registered;

        /// <summary>Is the side object registered under a token other than its origin (a rule without a node of its own, keyed by its first token)?</summary>
        private bool KeyedByOtherToken => _registered && _keyNode.IsToken && !(ReferenceEquals(_keyNode, Origin.Green) && _keyOrdinal == Origin.Ordinal);

        // ---------------------------------------------------------------- the stream tokens of the context

        private bool _spanKnown;
        private int _first;     // stream ordinal of the first token (ANTLR's Start, LT(1) when the rule is entered)
        private int _end;       // stream ordinal after the last token (Stop is the token before it, LT(-1) when the rule is left)

        private int _leading = -1;  // stream ordinal of the first token, when the bridge took tokens before the origin (M.)
        private IToken _start;  // the first token, when the transformation moved it
        private IToken _stop;   // the last token, when the transformation moved it

        /// <summary>The bridge built the context from the tokens before the origin as well: <c>M.</c> of a variable name (the new tree keeps the prefix in the declaration).</summary>
        internal void StartsAt(int ordinal) => _leading = ordinal;

        /// <summary>
        /// Records that the transformation moved the context's first token (an ELSE block that starts at its ELSE); called by the
        /// context's <c>Start</c> setter.
        /// </summary>
        internal void RecordStart(IToken token) => _start = token;

        /// <summary>Records that the transformation moved the context's last token; called by the context's <c>Stop</c> setter.</summary>
        internal void RecordStop(IToken token) => _stop = token;

        /// <summary>The first token (the context's <c>Start</c>); set, it moves the context's first token, which records it here.</summary>
        public IToken Start
        {
            get => IsLinkTarget ? StartToken : Context.Start;
            set => Context.Start = value;
        }

        /// <summary>The last token (the context's <c>Stop</c>); set, it moves the context's last token, which records it here.</summary>
        public IToken Stop
        {
            get => IsLinkTarget ? StopToken : Context.Stop;
            set => Context.Stop = value;
        }

        /// <summary>
        /// Computes the stream tokens of the context, once, when the bridge has built the tree (<see cref="ComputeSpans"/>): the
        /// facts are read later, also while method bodies are bound and emitted in parallel, and then only read this state.
        /// </summary>
        private void Span()
        {
            if (!_spanKnown)
            {
                var (first, end) = ComputeSpan();
                if (_leading >= 0 && _leading < first)
                {
                    first = _leading;
                }
                _first = first;
                _end = AfterStrayEos(first, end);
                _spanKnown = true;
            }
        }

        /// <summary>Is the span of the context computed (by <see cref="ComputeSpans"/>)?</summary>
        internal bool SpanKnown => _spanKnown;

        /// <summary>
        /// Computes the spans and the parts (<see cref="ComputeParts"/>) of the side objects of a bridged tree, while the bridge still
        /// runs on one thread: they read the origins (<see cref="XsOrigin"/>), whose token counts are built on first use and shared by
        /// every node of the file. The parts read the rules of the enclosing side objects, classified first; whether a context contains
        /// a cast reads the spans and the cast rules of all side objects.
        /// </summary>
        internal static void ComputeSpans(IEnumerable<XsNode> xsnodes, CSharpParseOptions options, IList<PragmaOption> pragmaOptions)
        {
            var all = new List<XsNode>(xsnodes);
            // from the last one to the first: a node comes after the nodes around it, so the tokens of an inner node are counted
            // before those of its outer nodes, which take the count over (XsOrigin.Build) instead of counting them again
            for (int i = all.Count - 1; i >= 0; i--)
            {
                all[i].Span();
            }
            foreach (var xsnode in all)
            {
                xsnode._shape = xsnode.Classify();
                xsnode._castKind = xsnode.ClassifyCast();
            }
            foreach (var xsnode in all)
            {
                xsnode.ComputeParts(options, pragmaOptions);
                xsnode.ComputeOperatorParts();
                xsnode._shapeKnown = true;
            }
            ComputeContainsCast(all);
        }

        /// <summary>
        /// An empty statement of the new tree (a UDC statement that is only an end of statement) has no context: ANTLR's
        /// <c>eos: EOS+</c> takes its EOS into the statement before, and every context that ended with that statement's EOS ends
        /// with the extra one (<c>ContextBridge.StrayEos</c>).
        /// </summary>
        private int AfterStrayEos(int first, int end)
        {
            if (end > first && end > 0 && Origin.StreamToken(end - 1).Type == XSharpLexer.EOS)
            {
                while (Origin.StreamToken(end).Type == XSharpLexer.EOS)
                {
                    end++;
                }
            }
            return end;
        }

        /// <summary>The stream tokens of the context: the node's, or the part of the node the role or the key stands for.</summary>
        private (int First, int End) ComputeSpan()
        {
            var o = Origin;
            if (KeyedByOtherToken)
            {
                // keyed by its first token: the calling convention of a declaration, the modifiers of a parameter (AS, REF, ... and
                // CONST); else a rule from its first token up to the end of the node (the rank of an array type written as an
                // element access, the INTO of a join)
                switch (o.Green)
                {
                    case Green.ParameterSyntax p:
                        return (_keyOrdinal, _keyOrdinal + (Present(p.ConstKeyword) ? 2 : 1));
                    case Green.LambdaParameterSyntax lp:
                        return (_keyOrdinal, _keyOrdinal + (Present(lp.ConstKeyword) ? 2 : 1));
                    case Green.MemberDeclarationSyntax:
                    case Green.LocalFunctionStatementSyntax:
                        return (_keyOrdinal, _keyOrdinal + 1);
                    case { IsToken: false } when _keyOrdinal >= o.Ordinal:
                        return (_keyOrdinal, o.End);
                }
                // else keyed by the token before it (the dimensions of a variable after its '['): the node's own tokens
            }
            switch (Role)
            {
                case XsRole.Modifiers:
                    return TokensOf(TokenList(o.Red<SyntaxNode>(), "Modifiers"));
                case XsRole.Accessors:
                    return TokensOf(TokenList(o.Red<SyntaxNode>(), "Accessors"));
                case XsRole.Signature:
                    {
                        var sig = XsSignature.Of(o.Red<SyntaxNode>());
                        return (o.OrdinalAt(sig.Identifier.FullSpan.Start), o.OrdinalAt(sig.LastToken.FullSpan.End));
                    }
                case XsRole.FirstCondBlock:
                    {
                        // condBlock: Cond=expression THEN? eos statementBlock
                        var ifs = o.Red<global::XSharp.Syntax.IfStatementSyntax>();
                        return (o.OrdinalAt(ifs.Condition.FullSpan.Start), o.OrdinalAt(ifs.Statements.FullSpan.End));
                    }
                case XsRole.Code:
                case XsRole.ExpressionList:
                    return CodeSpan(o);
                case XsRole.LambdaParameters:
                case XsRole.ParameterList:
                    {
                        var ps = o.Red<SyntaxNode>() switch
                        {
                            global::XSharp.Syntax.CodeblockExpressionSyntax cb => cb.Parameters,
                            global::XSharp.Syntax.LambdaExpressionSyntax lam => lam.Parameters,
                            global::XSharp.Syntax.AnonymousMethodExpressionSyntax am => am.Parameters,
                            _ => default,
                        };
                        if (ps.Count > 0)
                        {
                            return (o.OrdinalAt(ps[0].FullSpan.Start), o.OrdinalAt(ps[ps.Count - 1].FullSpan.End));
                        }
                        break;
                    }
                case XsRole.NameDot:
                    // nameDot: the name with its closing dot
                    return (o.Ordinal, o.End + 1);
                case XsRole.Node:
                    switch (o.Green)
                    {
                        case Green.CaseClauseSyntax:
                        case Green.ElseIfClauseSyntax:
                        case Green.CatchClauseSyntax:
                        case Green.RecoverClauseSyntax:
                            // condBlock, catchBlock, recoverBlock: after CASE, ELSEIF, CATCH or RECOVER
                            return (o.OrdinalAt(o.Red<SyntaxNode>().GetFirstToken().FullSpan.End), o.End);
                        case Green.DeclarationExpressionSyntax:
                            // designationExpr, designationTypeExpr: the parenthesized variables, after VAR or LOCAL
                            return (o.OrdinalAt(o.Red<global::XSharp.Syntax.DeclarationExpressionSyntax>().OpenParenToken.FullSpan.Start), o.End);
                    }
                    break;
            }
            return (o.Ordinal, o.End);
        }

        /// <summary>
        /// codeblockCode or codeblockExprList of a codeblock, lambda, anonymous method or macro: what follows the parameters (and the
        /// arrow or the opening brace) up to the closing brace, or the macro up to its end of statement.
        /// </summary>
        private static (int First, int End) CodeSpan(XsOrigin o)
        {
            switch (o.Red<SyntaxNode>())
            {
                case global::XSharp.Syntax.CodeblockExpressionSyntax cb:
                    {
                        int start = cb.OpenPipeToken.FullSpan.End;
                        if (Present(cb.ClosePipeToken))
                        {
                            start = cb.ClosePipeToken.FullSpan.End;
                        }
                        if (Present(cb.ArrowToken))
                        {
                            start = cb.ArrowToken.FullSpan.End;
                        }
                        return (o.OrdinalAt(start), o.OrdinalAt(cb.CloseBraceToken.FullSpan.Start));
                    }
                case global::XSharp.Syntax.LambdaExpressionSyntax lam:
                    return (o.OrdinalAt(lam.ArrowToken.FullSpan.End), o.OrdinalAt(lam.CloseBraceToken.FullSpan.Start));
                case global::XSharp.Syntax.AnonymousMethodExpressionSyntax am:
                    return (o.OrdinalAt(am.OpenBraceToken.FullSpan.End), o.OrdinalAt(am.CloseBraceToken.FullSpan.Start));
                case global::XSharp.Syntax.MacroScriptSyntax macro:
                    return (o.Ordinal, Present(macro.Eos) ? o.OrdinalAt(macro.Eos.FullSpan.Start) : o.End);
            }
            return (o.Ordinal, o.End);
        }

        /// <summary>The stream tokens of a list of tokens of the node (modifiers, accessors).</summary>
        private (int First, int End) TokensOf(SyntaxTokenList tokens)
        {
            if (tokens.Count == 0)
            {
                return (Origin.Ordinal, Origin.Ordinal);
            }
            return (Origin.OrdinalAt(tokens[0].FullSpan.Start), Origin.OrdinalAt(tokens[tokens.Count - 1].FullSpan.End));
        }

        private static readonly ConcurrentDictionary<(Type, string), Func<SyntaxNode, SyntaxTokenList>> s_tokenLists =
            new ConcurrentDictionary<(Type, string), Func<SyntaxNode, SyntaxTokenList>>();

        /// <summary>A token list of a declaration node by its name (the declarations have their modifiers in a slot of their own).</summary>
        private static SyntaxTokenList TokenList(SyntaxNode node, string name)
        {
            var get = s_tokenLists.GetOrAdd((node.GetType(), name), key =>
            {
                var property = key.Item1.GetProperty(key.Item2) ?? throw new InvalidOperationException(key.Item1.Name + " has no " + key.Item2);
                return n => (SyntaxTokenList)property.GetValue(n);
            });
            return get(node);
        }

        private static bool Present(SyntaxToken token) => token.Node != null && !token.IsMissing;

        private static bool Present(GreenNode token) => token != null && !token.IsMissing;

        /// <summary>The first token (the context's <c>Start</c>).</summary>
        private IToken StartToken
        {
            get
            {
                if (_start != null)
                {
                    return _start;
                }
                Span();
                return Origin.StreamToken(_first);
            }
        }

        /// <summary>The token before the end (the context's <c>Stop</c>); null at the start of the stream.</summary>
        private IToken StopToken
        {
            get
            {
                if (_stop != null)
                {
                    return _stop;
                }
                Span();
                return _end > 0 ? Origin.StreamToken(_end - 1) : null;
            }
        }

        // ---------------------------------------------------------------- the sequence point (state set by the transformation)

        private int _bpStart = -1;
        private int _bpLength = -1;

        // recorded by the context's methods of the same name (without Record)

        internal void RecordSequencePoint(IToken start, IToken end) => XSharpParserRuleContext.SequencePointSpan(start, end, ref _bpStart, ref _bpLength);

        internal void RecordSequencePoint(IToken next) => XSharpParserRuleContext.SequencePointLength(StartToken, next, ref _bpLength);

        internal void RecordSequencePoint() => XSharpParserRuleContext.SequencePointSpan(StartToken, StopToken, ref _bpStart, ref _bpLength);

        internal void RecordClearSequencePoint()
        {
            _bpStart = -1;
            _bpLength = -1;
        }

        // set by the transformation on the side object: written through to the context, which records it here

        public void SetSequencePoint(IToken start, IToken end) => Context.SetSequencePoint(start, end);

        public void SetSequencePoint(IToken next) => Context.SetSequencePoint(next);

        public void SetSequencePoint() => Context.SetSequencePoint();

        public void ClearSequencePoint() => Context.ClearSequencePoint();

        /// <summary>
        /// The sequence point from the first token up to the end of <paramref name="end"/> (for an end of statement: up to the last
        /// token before it); written through to the context like the other overloads.
        /// </summary>
        internal void SetSequencePoint(XsNode end) => Context.SetSequencePoint(end?.Context);

        // ---------------------------------------------------------------- the facts

        private object TreePosition() => _bpStart >= 0 ? _bpStart : StartToken.StartIndex;

        private object TreeFullWidth()
        {
            if (_bpLength > 0)
            {
                return _bpLength;
            }
            var start = StartToken;
            var stop = StopToken;
            return stop != null ? stop.StopIndex - start.StartIndex + 1 : start.StopIndex - start.StartIndex + 1;
        }

        private object TreeSourceFileName() => (StartToken as XSharpToken)?.SourceName;

        private object TreeLine() => (StartToken as XSharpToken)?.Line ?? 0;

        private object TreeColumn() => StartToken.Column;

        private object TreeSourceSymbol() => (StartToken as XSharpToken)?.SourceSymbol;

        private object TreeFirstToken() => StartToken;

        /// <summary>The text of the context's tokens, without trivia (ANTLR's <c>GetText</c>).</summary>
        private object TreeSourceText()
        {
            // the tokens of the node: a first or last token the transformation moved does not change the context's children
            Span();
            var text = new StringBuilder();
            for (int i = _first; i < _end; i++)
            {
                text.Append(Origin.StreamToken(i).Text);
            }
            return text.ToString();
        }

        /// <summary>The bridge builds no <c>script</c> context: a script is parsed by ANTLR.</summary>
        private object TreeIsScript() => false;

        /// <summary>The context of a DEFINE declaration itself (<c>vodefine</c>), not its modifiers.</summary>
        private object TreeIsDefine() => Role == XsRole.Node && Origin.Green is Green.DefineDeclarationSyntax;

        // ---------------------------------------------------------------- SequencePointNode

        /// <summary>
        /// The node a sequence point or a diagnostic span uses: a statement itself; else the enclosing node when it is a statement
        /// (other than IF and DO CASE), a statement block, a class member, or an expression that the node is a part of (member
        /// access, assignment, binary expression, method or constructor call, IIF, parenthesized expression, query, ...); else the
        /// node itself (also below a declaration list, whose variables keep their own span).
        /// </summary>
        private object TreeSequencePointNode()
        {
            if (IsStatement(this))
            {
                return this;
            }
            if (Parent == null)
            {
                if (!ParentHasNoSideObject || _inPlainWrapper)
                {
                    // the root, or a node in a primaryExpression or entity wrapper: neither takes the sequence point
                    return this;
                }
                // the enclosing rule has no side object and no node in the new tree to read its kind off: an expression list, a
                // localvar, classvar, memvar or vostruct member, a constructor chain, an access member, assignment or statement block
                // built without an origin; answered by the context
                return Unanswered;
            }
            return IsSequencePointParent(Parent, this) ? Parent : this;
        }

        /// <summary>A <c>statement</c> context: the node of a statement.</summary>
        private static bool IsStatement(XsNode n) => n.Role == XsRole.Node && n.Origin.Green is Green.StatementSyntax;

        /// <summary>Does the sequence point of <paramref name="child"/> go to <paramref name="parent"/> (the context answer's list)?</summary>
        private static bool IsSequencePointParent(XsNode parent, XsNode child)
        {
            var green = parent.Origin.Green;
            switch (parent.Role)
            {
                case XsRole.Node:
                    switch (green)
                    {
                        case Green.IfStatementSyntax:
                        case Green.DoCaseStatementSyntax:
                            // the condition blocks keep their own sequence points
                            return false;
                        case Green.StatementSyntax:
                        case Green.StatementBlockSyntax:
                        case Green.ParenthesizedExpressionSyntax:
                        case Green.VariableDeclarationSyntax:
                        case Green.AssignmentExpressionSyntax:
                        case Green.ObjectCreationExpressionSyntax:
                        case Green.GlobalAttributeDeclarationSyntax:
                            return true;
                        case Green.BinaryExpressionSyntax b:
                            // not the alias operator (aliasedExpression)
                            return b.OperatorToken.RawKind != XSharpLexer.ALIAS;
                        case Green.InvocationExpressionSyntax inv:
                            return !IsBound(inv) && ContextBridge.IsMethodCall(inv, parent.Origin.Table.Dialect);
                        case Green.MemberAccessExpressionSyntax m:
                            // an accessMember, not a type written as a member access (its contexts are built from the same node)
                            return !SameNode(parent, child) && !IsBound(m) && ContextBridge.IsAccessMember(m);
                        case Green.ImplicitMemberAccessExpressionSyntax im:
                            return !SameNode(parent, child) && ContextBridge.IsAccessMember(im);
                    }
                    return false;
                case XsRole.ForAssignment:
                    // the assignment or comparison of a FOR statement
                    return true;
                case XsRole.Value:
                    // iif, linqQuery
                    return green is Green.InvocationExpressionSyntax || green is Green.QueryExpressionSyntax;
                case XsRole.Member:
                    // a classmember around a member declaration of a class
                    return green is Green.MethodDeclarationSyntax || green is Green.ConstructorDeclarationSyntax || green is Green.DestructorDeclarationSyntax
                        || green is Green.OperatorDeclarationSyntax || green is Green.PropertyDeclarationSyntax || green is Green.FieldDeclarationSyntax
                        || green is Green.EventDeclarationSyntax || green is Green.TypeDeclarationSyntax || green is Green.DelegateDeclarationSyntax
                        || green is Green.EnumDeclarationSyntax || green is Green.DllDeclarationSyntax;
            }
            return false;
        }

        private static bool SameNode(XsNode a, XsNode b) => ReferenceEquals(a.Origin.Green, b.Origin.Green) && a.Origin.Ordinal == b.Origin.Ordinal;

        /// <summary>Is the expression a part of a conditional access (<c>a?.b()</c>): its receivers end in a member or element binding?</summary>
        private static bool IsBound(Green.ExpressionSyntax expr)
        {
            while (true)
            {
                switch (expr)
                {
                    case Green.InvocationExpressionSyntax inv:
                        expr = inv.Expression;
                        break;
                    case Green.MemberAccessExpressionSyntax m:
                        expr = m.Expression;
                        break;
                    case Green.ElementAccessExpressionSyntax ea:
                        expr = ea.Expression;
                        break;
                    default:
                        return expr is Green.MemberBindingExpressionSyntax || expr is Green.ElementBindingExpressionSyntax;
                }
            }
        }
    }
}
