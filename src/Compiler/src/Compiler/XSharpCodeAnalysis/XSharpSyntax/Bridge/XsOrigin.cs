//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.PooledObjects;
using Antlr4.Runtime;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;

namespace LanguageService.CodeAnalysis.XSharp.SyntaxParser
{
    public partial class XSharpParserRuleContext
    {
        /// <summary>
        /// The new parser's node this context was bridged from, for the construct families the tree transformation lowers from the
        /// new tree (<see cref="global::XSharp.Syntax.Bridge.XsOrigin"/>); null for contexts of ANTLR's parser and for families
        /// still lowered from the context.
        /// </summary>
        internal global::XSharp.Syntax.Bridge.XsOrigin? XsOrigin;

        /// <summary>
        /// The side object of this context (<see cref="global::XSharp.Syntax.Bridge.XsNode"/>), created with its
        /// <see cref="XsOrigin"/>; null when the bridge gave the context no origin.
        /// </summary>
        internal global::XSharp.Syntax.Bridge.XsNode? XsNode { get; set; }

        /// <summary>
        /// The carrier side object of a context the bridge registers without an <see cref="XsNode"/> (an end of statement, an
        /// identifier, the <c>primaryExpression</c> around a primary, ...): created by <see cref="global::XSharp.Syntax.Bridge.XsLowerTable.Register"/>
        /// so that the transformation reads every child through a side object; never a link target
        /// (<see cref="global::XSharp.Syntax.Bridge.XsNode.IsLinkTarget"/>). Null when the context has an <see cref="XsNode"/>.
        /// </summary>
        internal global::XSharp.Syntax.Bridge.XsNode? XsCarrier;
    }
}

namespace XSharp.Syntax.Bridge
{
    using XSharp.Syntax.InternalSyntax;

    /// <summary>
    /// What a bridged context's children are, per occurrence: the contexts the bridge built from the new tree's nodes, keyed by the
    /// node, the ordinal of its first stream token and a role. The factory's green-node cache may hand out one green instance for
    /// two equal nodes, which then stands for two contexts, so the node alone names no occurrence. The first stream token does, as
    /// a red node's position does in Roslyn. An empty node has the token after it, which is the
    /// <c>Start</c> (ANTLR's <c>LT(1)</c>) of its context too.
    /// </summary>
    internal sealed class XsLowerTable
    {
        private readonly IReadOnlyList<IToken> _tokens;
        private readonly IToken _eof;
        private readonly Dictionary<(GreenNode Node, int Ordinal, XsRole Role), XSharpParserRuleContext> _contexts =
            new Dictionary<(GreenNode, int, XsRole), XSharpParserRuleContext>();

        internal XsLowerTable(IReadOnlyList<IToken> tokens, IToken eof, XSharpDialect dialect)
        {
            _tokens = tokens;
            _eof = eof;
            Dialect = dialect;
        }

        /// <summary>The dialect of the file: it decides which rule some nodes are (TYPE(x) is a conversion or a call).</summary>
        internal XSharpDialect Dialect { get; }

        private readonly Dictionary<(GreenNode Node, int Ordinal, XsRole Role), XsNode> _nodes =
            new Dictionary<(GreenNode, int, XsRole), XsNode>();

        /// <summary>
        /// Registers the context built from <paramref name="node"/> at stream ordinal <paramref name="ordinal"/>, and its side object
        /// (<see cref="XsOrigin.Node(SyntaxNode, XsRole)"/>). Most contexts the bridge registers have no side object of their own (an
        /// end of statement, an identifier, the <c>entity</c> around a declaration, the <c>primaryExpression</c> around a primary):
        /// they get a carrier (<see cref="XsNode.Carrier"/>), built from the key, which is not the XNode of their generated nodes.
        /// </summary>
        internal void Register(GreenNode node, int ordinal, XSharpParserRuleContext context, XsRole role = XsRole.Node)
        {
            var key = (node, ordinal, role);
            if (_contexts.ContainsKey(key))
            {
                // an internal error of the bridge: the file falls back to ANTLR (CompilerBridge.TryParse)
                throw new InvalidOperationException("two contexts for one node occurrence: " + (XsSyntaxKind)node.RawKind + " at ordinal " + ordinal);
            }
            _contexts.Add(key, context);
            if (!_firstKeys.ContainsKey(context))
            {
                _firstKeys.Add(context, key);
            }
            var xsnode = context.XsNode;
            if (xsnode != null)
            {
                _nodes.Add(key, xsnode);
                xsnode.Register(node, ordinal, role);
            }
            else
            {
                var carrier = context.XsCarrier;
                if (carrier == null)
                {
                    carrier = XsNode.Carrier(new XsOrigin(node, ordinal, this), role, context);
                    context.XsCarrier = carrier;
                }
                else
                {
                    carrier.AddCarrierKey(key);
                }
                _nodes.Add(key, carrier);
            }
        }

        /// <summary>The key of the first registration of each context.</summary>
        private readonly Dictionary<XSharpParserRuleContext, (GreenNode Node, int Ordinal, XsRole Role)> _firstKeys =
            new Dictionary<XSharpParserRuleContext, (GreenNode, int, XsRole)>();

        /// <summary>
        /// Gives a side object created after its context was registered (a calling convention of a signature, an attribute block) the key
        /// of that registration, and registers it in the side-object table under that key.
        /// </summary>
        internal void RegisterEarlier(XsNode xsnode)
        {
            if (_firstKeys.TryGetValue(xsnode.Context, out var key))
            {
                xsnode.Register(key.Node, key.Ordinal, key.Role);
                _nodes[key] = xsnode;
                // the carrier the context got at its registration gives way to the side object
                var carrier = xsnode.Context.XsCarrier;
                if (carrier != null)
                {
                    foreach (var other in carrier.CarrierKeys)
                    {
                        _nodes[other] = xsnode;
                    }
                    xsnode.Context.XsCarrier = null;
                }
            }
        }

        internal XSharpParserRuleContext Context(GreenNode node, int ordinal, XsRole role)
        {
            if (_contexts.TryGetValue((node, ordinal, role), out var context))
            {
                return context;
            }
            throw new InvalidOperationException("no context for " + (XsSyntaxKind)node.RawKind + " at ordinal " + ordinal);
        }

        /// <summary>The context registered for a node occurrence, null when there is none.</summary>
        internal XSharpParserRuleContext? TryContext(GreenNode node, int ordinal, XsRole role)
            => _contexts.TryGetValue((node, ordinal, role), out var context) ? context : null;

        /// <summary>The side object of the context registered for a node occurrence.</summary>
        internal XsNode Node(GreenNode node, int ordinal, XsRole role)
        {
            if (_nodes.TryGetValue((node, ordinal, role), out var xsnode))
            {
                return xsnode;
            }
            throw new InvalidOperationException("no side object for " + (XsSyntaxKind)node.RawKind + " at ordinal " + ordinal);
        }

        /// <summary>The side object of the context registered for a node occurrence, null when there is none.</summary>
        internal XsNode? TryNode(GreenNode node, int ordinal, XsRole role)
            => _nodes.TryGetValue((node, ordinal, role), out var xsnode) ? xsnode : null;

        private readonly Dictionary<(GreenNode Node, int Ordinal), int> _counts = new Dictionary<(GreenNode, int), int>();

        /// <summary>Records the number of stream tokens of the node occurrence that starts at <paramref name="ordinal"/>.</summary>
        internal void SetStreamCount(GreenNode node, int ordinal, int count) => _counts[(node, ordinal)] = count;

        /// <summary>The number of stream tokens of a node occurrence an origin has counted already.</summary>
        internal bool TryStreamCount(GreenNode node, int ordinal, out int count) => _counts.TryGetValue((node, ordinal), out count);

        /// <summary>The stream token at <paramref name="ordinal"/>, EOF behind the last one.</summary>
        internal IToken Token(int ordinal) => ordinal < _tokens.Count ? _tokens[ordinal] : _eof;

        /// <summary>
        /// The number of stream tokens a tree token at <paramref name="ordinal"/> stands for: two for a merged token ('>' '>' as
        /// RSHIFT, ']' '[' as one RBRKT), none for a missing token, the zero-width OmittedExpressionToken and EOF, else one.
        /// The same rule as the bridge's cursor (<c>ContextBridge.Skip</c>).
        /// </summary>
        internal int StreamTokens(GreenNode token, int ordinal)
        {
            var kind = (XsSyntaxKind)token.RawKind;
            if (token.IsMissing || kind == XsSyntaxKind.OmittedExpressionToken || kind == XsSyntaxKind.EndOfFileToken || ordinal >= _tokens.Count)
            {
                return 0;
            }
            if (ordinal + 1 < _tokens.Count)
            {
                var first = _tokens[ordinal];
                var second = _tokens[ordinal + 1];
                if (token.Width > first.Text.Length && token.Width >= first.Text.Length + second.Text.Length &&
                    ((kind == XsSyntaxKind.RSHIFT && first.Type == (int)XsSyntaxKind.GT && second.Type == (int)XsSyntaxKind.GT) ||
                     (kind == XsSyntaxKind.RBRKT && first.Type == (int)XsSyntaxKind.RBRKT && second.Type == (int)XsSyntaxKind.LBRKT)))
                {
                    return 2;
                }
            }
            return 1;
        }
    }

    /// <summary>Which context of a node occurrence: the node's own, or one the bridge builds for it in a different shape.</summary>
    internal enum XsRole : byte
    {
        /// <summary>The context built from the node.</summary>
        Node,

        /// <summary>
        /// The <c>condBlock</c> of the first IF block, which has no node of its own in the new tree (the IF statement holds its
        /// condition and statements).
        /// </summary>
        FirstCondBlock,

        /// <summary>
        /// The assignment (or, for <c>FOR i = 1</c>, the comparison) of a plain FOR statement: one expression in ANTLR, the
        /// variable and the initial value apart in the new tree.
        /// </summary>
        ForAssignment,

        /// <summary>
        /// The <c>argumentList</c> after <c>DO proc WITH</c>: keyed by the DO statement, because an empty argument list has no
        /// node of its own in the new tree.
        /// </summary>
        DoArguments,

        /// <summary>
        /// The <c>localdecl</c>, <c>fielddecl</c> or <c>memvardecl</c> of a declaration statement (<c>declarationStmt</c>,
        /// <c>fieldStmt</c>, <c>memvardeclStmt</c>): both contexts are built from the statement node.
        /// </summary>
        Declaration,

        /// <summary>
        /// The <c>attributes</c> of a declaration or parameter: keyed by the first attribute list, because the lists are a slot
        /// of the declaration and have no node of their own (one list is its own node, keyed with <see cref="Node"/> for its
        /// <c>attributeBlock</c>).
        /// </summary>
        Attributes,

        /// <summary>
        /// The <c>signature</c> of a function, procedure or method: built from the declaration node, which holds the name, the
        /// parameters, the return type and the calling convention itself.
        /// </summary>
        Signature,

        /// <summary>
        /// The modifiers context of a declaration (<c>funcprocModifiers</c>, <c>memberModifiers</c>, ...): built from the
        /// declaration node, whose modifier tokens are a slot without a node of their own.
        /// </summary>
        Modifiers,

        /// <summary>
        /// The <c>entity</c> or <c>classmember</c> context that wraps a declaration: built from the declaration node, whose own
        /// context (<see cref="Node"/>) is its child. Also the <c>fromBodyClause</c> that wraps the <c>fromClause</c> of a FROM
        /// clause in a query body.
        /// </summary>
        Member,

        /// <summary>
        /// The <c>expressionList</c> of a single line accessor (<c>SET a := x, b := y</c>, <c>ADD ...</c>): keyed by the accessor,
        /// because the expressions are a separated list without a node of their own. Also the <c>codeblockExprList</c> of a
        /// codeblock, lambda or anonymous method, keyed by that expression.
        /// </summary>
        ExpressionList,

        /// <summary>
        /// The value inside a literal or a usual type name used as an expression (<c>literalValue</c>, <c>parserLiteralValue</c>,
        /// <c>usualTypeName</c>), and the rule inside the primary of an IIF, a literal array, an anonymous type or a tuple
        /// (<c>iif</c>, <c>literalArray</c>, <c>anonType</c>, <c>tupleExpr</c>), and the <c>codeblock</c> or
        /// <c>anonymousMethodExpression</c> inside its primary: built from the same node as the primary around it.
        /// Also the <c>objectinitializer</c> or <c>collectioninitializer</c> inside an <c>objectOrCollectioninitializer</c>, which
        /// is built from the same initializer node, the <c>linqQuery</c> inside the primary of a query, the <c>tupleType</c>
        /// inside a <c>tupleDatatype</c>, and the <c>aliasExpression</c> inside an <c>aliasedExpression</c>.
        /// </summary>
        Value,

        /// <summary>
        /// The argument list of an element access (<c>bracketedArgumentList</c>): keyed by the first argument, because the
        /// arguments are a separated list without a node of its own (one argument is its own node, keyed with <see cref="Node"/>
        /// for its <c>unnamedArgument</c>).
        /// </summary>
        Arguments,

        /// <summary>
        /// The <c>argumentList</c> of a call (<c>methodCall</c>, <c>xFunctionExpression</c>, <c>ctorCall</c>): keyed by the invocation
        /// or object creation, because an empty argument list has no node of its own in the new tree.
        /// </summary>
        CallArguments,

        /// <summary>
        /// The <c>initializervalue</c> of a member initializer and the <c>initializerMember</c> of a collection initializer: keyed
        /// by the value or element node, whose own context (the expression, the nested initializer or the <c>complexInitExpr</c>)
        /// is its child.
        /// </summary>
        Initializer,

        /// <summary>
        /// The <c>codeblockCode</c> of a codeblock, lambda or anonymous method: keyed by that expression, whose body is a slot
        /// for the expressions and one for the statement block, without a node around them.
        /// </summary>
        Code,

        /// <summary>
        /// The <c>lambdaParameterList</c> of a codeblock or lambda with parameters: keyed by that expression, because the
        /// parameters are a separated list without a node of their own.
        /// </summary>
        LambdaParameters,

        /// <summary>
        /// The <c>codeblockParamList</c> or <c>explicitAnonymousFunctionParamList</c>, inside the <c>lambdaParameterList</c> of a
        /// codeblock or lambda or directly in an anonymous method: keyed by that expression.
        /// </summary>
        ParameterList,

        /// <summary>
        /// The <c>typeName</c> of a type. A name in the new tree is one node, where the grammar has up to six rules around each
        /// other (<c>simpleDatatype</c>, <c>typeName</c>, <c>name</c>, <c>aliasedName</c>, <c>simpleName</c>, <c>identifier</c>):
        /// each of them has a role of its own, keyed by that node.
        /// </summary>
        TypeName,

        /// <summary>The <c>name</c> or <c>nameDot</c> of a name node, and the <c>identifierName</c> of an identifier token.</summary>
        Name,

        /// <summary>The <c>aliasedName</c> of a name node.</summary>
        AliasedName,

        /// <summary>The <c>simpleName</c> of a name node.</summary>
        SimpleName,

        /// <summary>The <c>identifier</c> of an identifier token, inside the rule that is keyed by the same token.</summary>
        Identifier,

        /// <summary>
        /// The <c>xppisin</c> (<c>IS name IN name</c>) of an XBase++ VAR or METHOD declaration: a slot of the declaration without a
        /// node of its own, and possibly empty.
        /// </summary>
        IsIn,

        /// <summary>
        /// The <c>nameDot</c> of a name prefix (<c>CLASS A.B.C</c>, an explicit interface): the name with its closing dot. Only the
        /// role of the side object (<see cref="XsNode.Role"/>); the context is registered with <see cref="Name"/>.
        /// </summary>
        NameDot,

        /// <summary>
        /// The <c>xppaccessors</c> (ACCESS, ASSIGN) of an XBase++ method or property: a token set of the declaration without a node of
        /// its own. Only the role of the side object; the context is not registered.
        /// </summary>
        Accessors,

        /// <summary>
        /// A <c>datatype</c> (a type, also one written as an expression: the type of a constructor call, a type argument of TYPEOF):
        /// tells it apart from the expression contexts of the same node kinds (a name, a member access). Only the role of the side
        /// object; the context is registered with <see cref="Node"/>.
        /// </summary>
        Datatype,
    }

    /// <summary>
    /// The new tree's node of a bridged context, for the tree transformation: the node (as a red node, so that its children have
    /// positions), the stream ordinal of its first token, and the table of its children's contexts. A child's occurrence is its
    /// position inside the node, turned into a stream ordinal by counting the node's tokens.
    /// </summary>
    internal sealed class XsOrigin
    {
        private readonly XsLowerTable _table;
        private SyntaxNode? _red;
        private int[]? _offsets;        // full start of each tree token (or child counted as a whole), relative to the node
        private int[]? _ordinals;       // stream ordinal of each of them
        private int[]? _widths;         // full width of a child counted as a whole, 0 for a token
        private int _end;               // stream ordinal after the node

        internal XsOrigin(GreenNode node, int ordinal, XsLowerTable table)
        {
            Green = node;
            Ordinal = ordinal;
            _table = table;
        }

        internal GreenNode Green { get; }

        /// <summary>The table of the contexts of the tree the node belongs to.</summary>
        internal XsLowerTable Table => _table;

        /// <summary>The stream ordinal of the node's first token.</summary>
        internal int Ordinal { get; }

        /// <summary>The node as a red node at position 0, typed.</summary>
        internal T Red<T>() where T : SyntaxNode => (T)(_red ??= Green.CreateRed());

        /// <summary>The stream token of a token of the node; null for an absent token.</summary>
        internal IToken? Token(SyntaxToken token)
            => token.Node == null || token.IsMissing ? null : _table.Token(OrdinalAt(token.FullSpan.Start));

        /// <summary>The second stream token of a merged tree token (the second '>' of RSHIFT), null for an absent token.</summary>
        internal IToken? SecondToken(SyntaxToken token)
            => token.Node == null || token.IsMissing ? null : _table.Token(OrdinalAt(token.FullSpan.Start) + 1);

        /// <summary>The context the bridge built for a child node of the node.</summary>
        internal T Context<T>(SyntaxNode child, XsRole role = XsRole.Node) where T : XSharpParserRuleContext
            => (T)_table.Context(child.Green, OrdinalAt(child.FullSpan.Start), role);

        /// <summary>The context the bridge built for a child token of the node (an identifier the grammar has a rule for).</summary>
        internal T Context<T>(SyntaxToken child, XsRole role = XsRole.Node) where T : XSharpParserRuleContext
            => (T)_table.Context(child.Node!, OrdinalAt(child.FullSpan.Start), role);

        /// <summary>
        /// The context the bridge built for a rule that spans several tokens of the node without a node of its own (a
        /// varidentifier <c>M.x</c>): keyed by <paramref name="key"/>, starting at <paramref name="first"/>.
        /// </summary>
        internal T Context<T>(SyntaxToken key, SyntaxToken first) where T : XSharpParserRuleContext
            => (T)_table.Context(key.Node!, OrdinalAt(first.FullSpan.Start), XsRole.Node);

        /// <summary>A context the bridge built for the node itself in a shape of its own (<see cref="XsRole"/>).</summary>
        internal T Own<T>(XsRole role) where T : XSharpParserRuleContext
            => (T)_table.Context(Green, Ordinal, role);

        /// <summary>A context the bridge built for the node itself in a shape of its own, null when there is none.</summary>
        internal T? OwnOpt<T>(XsRole role) where T : XSharpParserRuleContext
            => (T?)_table.TryContext(Green, Ordinal, role);

        // ---------------------------------------------------------------- the children's side objects (the twins of the context reads)

        /// <summary>The side object of the context the bridge built for a child node of the node (<see cref="Context{T}(SyntaxNode, XsRole)"/>).</summary>
        internal XsNode Node(SyntaxNode child, XsRole role = XsRole.Node)
            => _table.Node(child.Green, OrdinalAt(child.FullSpan.Start), role);

        /// <summary>The side object of the context the bridge built for a child token of the node (<see cref="Context{T}(SyntaxToken, XsRole)"/>).</summary>
        internal XsNode Node(SyntaxToken child, XsRole role = XsRole.Node)
            => _table.Node(child.Node!, OrdinalAt(child.FullSpan.Start), role);

        /// <summary>
        /// The side object of the context the bridge built for a rule that spans several tokens of the node without a node of its own
        /// (<see cref="Context{T}(SyntaxToken, SyntaxToken)"/>): keyed by <paramref name="key"/>, starting at <paramref name="first"/>.
        /// </summary>
        internal XsNode Node(SyntaxToken key, SyntaxToken first)
            => _table.Node(key.Node!, OrdinalAt(first.FullSpan.Start), XsRole.Node);

        /// <summary>The side object of a child node, null when the child is absent (<see cref="ContextOpt{T}"/>).</summary>
        internal XsNode? NodeOpt(SyntaxNode? child)
            => child == null ? null : Node(child);

        /// <summary>The side object of a child node that the bridge may have built no context for, null then (<see cref="TryContext{T}"/>).</summary>
        internal XsNode? TryNode(SyntaxNode child)
            => _table.TryNode(child.Green, OrdinalAt(child.FullSpan.Start), XsRole.Node);

        /// <summary>The side object of a context the bridge built for the node itself in a shape of its own (<see cref="Own{T}"/>).</summary>
        internal XsNode OwnNode(XsRole role)
            => _table.Node(Green, Ordinal, role);

        /// <summary>The side object of a context the bridge built for the node itself in a shape of its own, null when there is none (<see cref="OwnOpt{T}"/>).</summary>
        internal XsNode? OwnNodeOpt(XsRole role)
            => _table.TryNode(Green, Ordinal, role);

        /// <summary>The side object of the <c>attributes</c> context of a child list of attribute lists, null when the list is empty (<see cref="Attributes{T}"/>).</summary>
        internal XsNode? AttributesNode(Microsoft.CodeAnalysis.SyntaxList<global::XSharp.Syntax.AttributeListSyntax> lists)
            => lists.Count == 0 ? null : Node(lists[0], XsRole.Attributes);

        /// <summary>The stream token the node starts with; the token itself for a context that is built from a token.</summary>
        internal IToken FirstToken => _table.Token(Ordinal);

        /// <summary>The stream ordinal after the node's last token (<see cref="Ordinal"/> for a node without stream tokens).</summary>
        internal int End
        {
            get
            {
                if (_offsets == null)
                {
                    Build(skip: true);
                }
                return _end;
            }
        }

        /// <summary>The stream token at <paramref name="ordinal"/>, EOF behind the last one.</summary>
        internal IToken StreamToken(int ordinal) => _table.Token(ordinal);

        /// <summary>
        /// The context of a child node that the bridge may have built no context for: an empty UDC statement whose end of
        /// statement the bridge folds into the statement before it.
        /// </summary>
        internal T? TryContext<T>(SyntaxNode child) where T : XSharpParserRuleContext
            => (T?)_table.TryContext(child.Green, OrdinalAt(child.FullSpan.Start), XsRole.Node);

        /// <summary>The context of a child node, null when the child is absent.</summary>
        internal T? ContextOpt<T>(SyntaxNode? child) where T : XSharpParserRuleContext
            => child == null ? null : Context<T>(child);

        /// <summary>The <c>attributes</c> context of a child list of attribute lists, null when the list is empty.</summary>
        internal T? Attributes<T>(Microsoft.CodeAnalysis.SyntaxList<global::XSharp.Syntax.AttributeListSyntax> lists) where T : XSharpParserRuleContext
            => lists.Count == 0 ? null : Context<T>(lists[0], XsRole.Attributes);

        /// <summary>
        /// The nodes of a node that is a list (the origin of a context built from a slot that holds a list): its elements, or the
        /// node itself when the list has one element (then the element is the node).
        /// </summary>
        internal IEnumerable<T> Items<T>() where T : SyntaxNode
        {
            if (Green.IsList)
            {
                // read the slots: ChildNodes() also creates the separators, and a token cannot have a list as its parent
                var list = Red<SyntaxNode>();
                for (int i = 0; i < list.SlotCount; i++)
                {
                    if (list.GetNodeSlot(i) is { } child)
                    {
                        yield return (T)child;
                    }
                }
            }
            else
            {
                yield return Red<T>();
            }
        }

        /// <summary>
        /// The stream ordinal of the first token at or after <paramref name="position"/> (relative to the node): the first token of
        /// a child that starts there, the next token for an empty child, the token after the node behind its last token.
        /// </summary>
        internal int OrdinalAt(int position)
        {
            if (_offsets == null)
            {
                Build(skip: true);
            }
            int low = Find(position);
            if (low > 0 && _widths![low - 1] > 0 && position < _offsets![low - 1] + _widths[low - 1])
            {
                // a position inside a child that was counted as a whole: count every token
                Build(skip: false);
                low = Find(position);
            }
            return low < _offsets!.Length ? _ordinals![low] : _end;
        }

        /// <summary>The first entry whose full start is at or after the position (the offsets are ascending).</summary>
        private int Find(int position)
        {
            int low = 0, high = _offsets!.Length;
            while (low < high)
            {
                int middle = (low + high) / 2;
                if (_offsets[middle] < position)
                {
                    low = middle + 1;
                }
                else
                {
                    high = middle;
                }
            }
            return low;
        }

        /// <summary>
        /// Collects the node's tokens. With <paramref name="skip"/>, a child node whose stream tokens another origin has counted
        /// already (an operand of a chain such as <c>a + b + c</c>, lowered before the node) is one entry with its width, so that
        /// a chain is not counted again on every level.
        /// </summary>
        private void Build(bool skip)
        {
            var offsets = ArrayBuilder<int>.GetInstance();
            var ordinals = ArrayBuilder<int>.GetInstance();
            var widths = ArrayBuilder<int>.GetInstance();
            int offset = 0;
            int ordinal = Ordinal;
            Collect(offsets, ordinals, widths, ref offset, ref ordinal, skip);
            _offsets = offsets.ToArrayAndFree();
            _ordinals = ordinals.ToArrayAndFree();
            _widths = widths.ToArrayAndFree();
            _end = ordinal;
            _table.SetStreamCount(Green, Ordinal, _end - Ordinal);
        }

        private void Collect(ArrayBuilder<int> offsets, ArrayBuilder<int> ordinals, ArrayBuilder<int> widths, ref int offset, ref int ordinal, bool skip)
        {
            // no recursion: a chain of operators is as deep as it has operators (a + b + c + ...)
            var open = ArrayBuilder<GreenNode>.GetInstance();
            open.Push(Green);
            bool root = true;
            while (open.Count > 0)
            {
                var node = open.Pop();
                if (node.IsToken)
                {
                    int count = _table.StreamTokens(node, ordinal);
                    if (count > 0)
                    {
                        offsets.Add(offset);
                        ordinals.Add(ordinal);
                        widths.Add(0);
                    }
                    offset += node.FullWidth;
                    ordinal += count;
                }
                else if (skip && !root && _table.TryStreamCount(node, ordinal, out int counted) && counted > 0)
                {
                    offsets.Add(offset);
                    ordinals.Add(ordinal);
                    widths.Add(node.FullWidth);
                    offset += node.FullWidth;
                    ordinal += counted;
                }
                else
                {
                    for (int i = node.SlotCount - 1; i >= 0; i--)
                    {
                        if (node.GetSlot(i) is { } slot)
                        {
                            open.Push(slot);
                        }
                    }
                }
                root = false;
            }
            open.Free();
        }
    }

    /// <summary>
    /// The slots of a declaration node that ANTLR's grammar puts into its <c>signature</c> rule (the name, the type parameters, the
    /// parameters, the return type, the constraints, the calling convention and the expression body), and the declaration's
    /// body: the signature has no node of its own in the new tree.
    /// </summary>
    internal readonly struct XsSignature
    {
        internal readonly SyntaxToken Identifier;
        internal readonly global::XSharp.Syntax.TypeParameterListSyntax? TypeParameters;
        internal readonly global::XSharp.Syntax.ParameterListSyntax? Parameters;
        internal readonly SyntaxToken AsKeyword;
        internal readonly global::XSharp.Syntax.TypeSyntax? ReturnType;
        internal readonly SyntaxList<global::XSharp.Syntax.TypeParameterConstraintClauseSyntax> Constraints;
        internal readonly SyntaxToken CallingConvention;
        internal readonly global::XSharp.Syntax.ArrowExpressionClauseSyntax? ExpressionBody;
        internal readonly global::XSharp.Syntax.StatementBlockSyntax Body;

        private XsSignature(SyntaxToken identifier, global::XSharp.Syntax.TypeParameterListSyntax? typeParameters,
            global::XSharp.Syntax.ParameterListSyntax? parameters, SyntaxToken asKeyword, global::XSharp.Syntax.TypeSyntax? returnType,
            SyntaxList<global::XSharp.Syntax.TypeParameterConstraintClauseSyntax> constraints, SyntaxToken callingConvention,
            global::XSharp.Syntax.ArrowExpressionClauseSyntax? expressionBody, global::XSharp.Syntax.StatementBlockSyntax body)
        {
            Identifier = identifier;
            TypeParameters = typeParameters;
            Parameters = parameters;
            AsKeyword = asKeyword;
            ReturnType = returnType;
            Constraints = constraints;
            CallingConvention = callingConvention;
            ExpressionBody = expressionBody;
            Body = body;
        }

        /// <summary>
        /// The signature of a function, procedure, local function or method node. A constructor has no <c>signature</c> in ANTLR's
        /// grammar; its parameters, calling convention and expression body are given the same way (no name, no return type: AS VOID
        /// is not one). A delegate has the slots of a signature without a body.
        /// </summary>
        internal static XsSignature Of(SyntaxNode declaration) => declaration switch
        {
            global::XSharp.Syntax.FunctionDeclarationSyntax f => new XsSignature(f.Identifier, f.TypeParameterList, f.ParameterList,
                f.AsKeyword, f.ReturnType, f.ConstraintClauses, f.CallingConvention, f.ExpressionBody, f.Body),
            global::XSharp.Syntax.LocalFunctionStatementSyntax lf => new XsSignature(lf.Identifier, lf.TypeParameterList, lf.ParameterList,
                lf.AsKeyword, lf.ReturnType, lf.ConstraintClauses, lf.CallingConvention, lf.ExpressionBody, lf.Body),
            global::XSharp.Syntax.MethodDeclarationSyntax m => new XsSignature(m.Identifier, m.TypeParameterList, m.ParameterList,
                m.AsKeyword, m.ReturnType, m.ConstraintClauses, m.CallingConvention, m.ExpressionBody, m.Body),
            global::XSharp.Syntax.FoxMethodSyntax fm => new XsSignature(fm.Identifier, fm.TypeParameterList, fm.ParameterList,
                fm.AsKeyword, fm.ReturnType, fm.ConstraintClauses, fm.CallingConvention, fm.ExpressionBody, fm.Body),
            global::XSharp.Syntax.XppMethodSyntax xm => new XsSignature(xm.Identifier, xm.TypeParameterList, xm.ParameterList,
                xm.AsKeyword, xm.ReturnType, xm.ConstraintClauses, xm.CallingConvention, xm.ExpressionBody, xm.Body),
            global::XSharp.Syntax.XppInlineMethodSyntax xi => new XsSignature(xi.Identifier, xi.TypeParameterList, xi.ParameterList,
                xi.AsKeyword, xi.ReturnType, xi.ConstraintClauses, xi.CallingConvention, xi.ExpressionBody, xi.Body),
            global::XSharp.Syntax.ConstructorDeclarationSyntax c => new XsSignature(default, null, c.ParameterList,
                default, null, default, c.CallingConvention, c.ExpressionBody, c.Body),
            global::XSharp.Syntax.DelegateDeclarationSyntax d => new XsSignature(d.Identifier, d.TypeParameterList, d.ParameterList,
                d.AsKeyword, d.ReturnType, d.ConstraintClauses, d.CallingConvention, null, null!),
            _ =>throw new InvalidOperationException("no signature in " + declaration.GetType().Name),
        };

        /// <summary>The last token of the signature (the <c>Stop</c> token of ANTLR's <c>signature</c> context).</summary>
        internal SyntaxToken LastToken
        {
            get
            {
                if (ExpressionBody != null)
                {
                    return ExpressionBody.GetLastToken();
                }
                if (CallingConvention.Node != null && !CallingConvention.IsMissing)
                {
                    return CallingConvention;
                }
                if (Constraints.Count > 0)
                {
                    return Constraints[Constraints.Count - 1].GetLastToken();
                }
                if (AsKeyword.Node != null && !AsKeyword.IsMissing && ReturnType != null)
                {
                    return ReturnType.GetLastToken();
                }
                if (Parameters != null)
                {
                    return Parameters.GetLastToken();
                }
                if (TypeParameters != null)
                {
                    return TypeParameters.GetLastToken();
                }
                return Identifier;
            }
        }
    }
}
