//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Linq.Expressions;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using Antlr4.Runtime;
using Antlr4.Runtime.Tree;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XP =LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;

namespace XSharp.Syntax.Bridge
{
    using XSharp.Syntax.InternalSyntax;
    using CoreSyntax = Microsoft.CodeAnalysis.Syntax.InternalSyntax;

    /// <summary>
    /// The compiler bridge: builds, from a Compiler-mode <see cref="XsSyntaxTree"/>, the ANTLR parse tree
    /// the generated <c>XSharpParser</c> builds for the same token stream: the <c>XSharpParser.*Context</c> objects (the labeled
    /// alternative subclasses), their labeled fields, parents, <c>Start</c>/<c>Stop</c>, and terminals over the original tokens
    /// (<see cref="StreamTokens"/>). It never looks at ANTLR's tree.
    /// <para>
    /// The bridge walks the new green tree in token order with a cursor (<see cref="_pos"/>, the ordinal of the next token), as the
    /// generated parser consumes the stream: a context's <c>Start</c> is the token at the cursor when it is entered (ANTLR's
    /// <c>LT(1)</c>), its <c>Stop</c> the token before the cursor when it is left (<c>LT(-1)</c>), so empty rules get ANTLR's
    /// values too. A matched tree token is the stream token at the cursor (no red tree, no token map). A construct
    /// without a builder throws <see cref="NotBridgedException"/>; the unit (entity or class member) that contains it becomes a
    /// <see cref="INotBridgedUnit"/> marker.
    /// </para>
    /// </summary>
    internal sealed partial class ContextBridge
    {
        private readonly IReadOnlyList<IToken> _tokens;
        private readonly IToken _eof;
        private readonly CSharpParseOptions _options;
        private int _pos;

        public ContextBridge(StreamTokens tokens, CSharpParseOptions options)
        {
            _tokens = tokens.Tokens;
            _eof = tokens.Eof;
            _options = options;
            _table = new XsLowerTable(_tokens, _eof, options.Dialect);
        }

        // ---------------------------------------------------------------- origins (families lowered from the new tree)

        /// <summary>The children's contexts of the families the tree transformation lowers from the new tree.</summary>
        private readonly XsLowerTable _table;

        /// <summary>Links a context of a lowered family to its node, which starts at stream ordinal <paramref name="at"/>.</summary>
        private T Origin<T>(T ctx, GreenNode node, int at) where T : XSharpParserRuleContext
        {
            return Origin(ctx, new XsOrigin(node, at, _table));
        }

        /// <summary>Links a second context to the node of a context of a lowered family (both contexts are built from one node).</summary>
        private T Origin<T>(T ctx, XsOrigin origin) where T : XSharpParserRuleContext
        {
            ctx.XsOrigin = origin;
            // its own side object, also when another context has the same origin; the role is set when the context is registered
            var xsnode = new XsNode(origin, XsRole.Node, ctx);
            ctx.XsNode = xsnode;
            // the member declaration of the new tree the bridge is in
            xsnode.InMember(_member, _inFoxMainProgram);
            // the side objects mirror the contexts' nesting: linked to the side object of the enclosing context, and the contexts
            // already below this one (a wrapped left operand) to this side object
            xsnode.LinkParent(ctx.Parent as XSharpParserRuleContext);
            for (int i = 0; i < ctx.ChildCount; i++)
            {
                (ctx.GetChild(i) as XSharpParserRuleContext)?.XsNode?.LinkParent(ctx);
            }
            origin.Table.RegisterEarlier(xsnode);
            return ctx;
        }

        /// <summary>
        /// The side object of the innermost member declaration of the new tree the bridge is in (a function, method, accessor, local
        /// function, ...), null outside a member: entered when the declaration's context is registered (<see cref="Child"/>), left
        /// with the context (<see cref="Exit"/>).
        /// </summary>
        private XsNode? _member;

        /// <summary>The bridge is in the statements of a FoxPro main program (<c>FoxMainProgramSyntax</c>).</summary>
        private bool _inFoxMainProgram;

        /// <summary>
        /// Marks the side objects of the contexts directly in <paramref name="wrapper"/>: <paramref name="wrapper"/> is a rule the bridge
        /// builds around the context of a node without a node of its own (the <c>primaryExpression</c> around a primary, the
        /// <c>entity</c> around a declaration), a rule that takes no sequence point (<see cref="XsNode.InPlainWrapper"/>).
        /// </summary>
        private static void PlainWrapper(XSharpParserRuleContext wrapper)
        {
            for (int i = 0; i < wrapper.ChildCount; i++)
            {
                (wrapper.GetChild(i) as XSharpParserRuleContext)?.XsNode?.InPlainWrapper();
            }
        }

        /// <summary>
        /// Gives the side object of <paramref name="ctx"/> a role of its own before (or without) the registration of the context: a
        /// part of the node that the role the context is registered with does not tell apart (<see cref="XsRole.NameDot"/>,
        /// <see cref="XsRole.Accessors"/>).
        /// </summary>
        private static T SideRole<T>(T ctx, XsRole role) where T : XSharpParserRuleContext
        {
            ctx.XsNode!.Register(ctx.XsOrigin!.Green, ctx.XsOrigin.Ordinal, role);
            return ctx;
        }

        /// <summary>
        /// Marks the side objects of the contexts directly in <paramref name="bare"/>, a rule the bridge builds without an origin (it
        /// has no node of its own in the new tree): which rule it is, for the facts that read the enclosing rule
        /// (<see cref="XsNode.UnderBareParent"/>).
        /// </summary>
        private static void BareParent(XSharpParserRuleContext bare, XsBareParent kind)
        {
            for (int i = 0; i < bare.ChildCount; i++)
            {
                (bare.GetChild(i) as XSharpParserRuleContext)?.XsNode?.UnderBareParent(kind);
            }
        }

        /// <summary>
        /// Links every side object of a bridged tree to the side object of its nearest enclosing context that has one
        /// (<see cref="XsNode.Enclosing"/>), once the tree is built: the contexts between are rules the bridge builds without an origin.
        /// </summary>
        internal static void LinkEnclosing(IParseTree root)
        {
            var stack = new Stack<(IParseTree Tree, XsNode? Enclosing)>();
            stack.Push((root, null));
            while (stack.Count > 0)
            {
                var (current, enclosing) = stack.Pop();
                if (current is XSharpParserRuleContext { XsNode: { } xsnode })
                {
                    xsnode.LinkEnclosing(enclosing);
                    enclosing = xsnode;
                }
                for (int i = current.ChildCount - 1; i >= 0; i--)
                {
                    if (current.GetChild(i) is ParserRuleContext child)
                    {
                        stack.Push((child, enclosing));
                    }
                }
            }
        }

        /// <summary>Links a <c>datatype</c> context to its node (<see cref="XsRole.Datatype"/>).</summary>
        private T DatatypeOrigin<T>(T ctx, GreenNode node, int at) where T : XSharpParserRuleContext
            => SideRole(Origin(ctx, node, at), XsRole.Datatype);

        /// <summary>Registers a child context of a lowered family, built from <paramref name="node"/> at stream ordinal <paramref name="at"/>.</summary>
        private T Child<T>(T ctx, GreenNode node, int at, XsRole role = XsRole.Node) where T : XSharpParserRuleContext
        {
            var xsnode = ctx.XsNode;
            bool first = xsnode != null && !xsnode.IsRegistered;
            _table.Register(node, at, ctx, role);
            if (first && xsnode!.DeclaresMember)
            {
                // the declaration is registered when it is entered: its parts and body are in this member
                _member = xsnode;
            }
            return ctx;
        }

        /// <summary>An expression child of a lowered family.</summary>
        private XP.ExpressionContext ChildExpr(ParserRuleContext parent, ExpressionSyntax expr)
        {
            int at = _pos;
            return Child(Expr(parent, expr), expr, at);
        }

        /// <summary>An end-of-statement child of a lowered family.</summary>
        private XP.EosContext ChildEos(ParserRuleContext parent, XsGreenToken eos)
        {
            int at = _pos;
            return Child(Eos(parent, eos), eos, at);
        }

        /// <summary>A statement block child of a lowered family.</summary>
        private XP.StatementBlockContext ChildBlock(ParserRuleContext parent, StatementBlockSyntax block)
        {
            int at = _pos;
            return Child(StatementBlock(parent, block), block, at);
        }

        private bool IsVO => _options.Dialect == XSharpDialect.VO || _options.Dialect == XSharpDialect.Vulcan;

        /// <summary>The not-bridged units of the last build, by kind.</summary>
        public List<INotBridgedUnit> NotBridged { get; } = new List<INotBridgedUnit>();

        // ---------------------------------------------------------------- contexts

        private static class Factory<T> where T : ParserRuleContext
        {
            /// <summary>
            /// Creates T for a parent: a rule context with (parent, invokingState); a labeled alternative with its base rule context
            /// and CopyFrom, as the generated parser does (the base is never added to the tree).
            /// </summary>
            public static readonly Func<ParserRuleContext?, T> Create = Build();

            private static Func<ParserRuleContext?, T> Build()
            {
                var parent = Expression.Parameter(typeof(ParserRuleContext), "parent");
                var type = typeof(T);
                var direct = type.GetConstructor(new[] { typeof(ParserRuleContext), typeof(int) });
                if (direct != null)
                {
                    return Expression.Lambda<Func<ParserRuleContext?, T>>(Expression.New(direct, parent, Expression.Constant(-1)), parent).Compile();
                }
                var baseType = type.BaseType!;
                var baseCtor = baseType.GetConstructor(new[] { typeof(ParserRuleContext), typeof(int) })!;
                var altCtor = type.GetConstructor(new[] { baseType })!;
                return Expression.Lambda<Func<ParserRuleContext?, T>>(
                    Expression.New(altCtor, Expression.New(baseCtor, parent, Expression.Constant(-1))), parent).Compile();
            }
        }

        /// <summary>Enters a rule: creates the context, adds it to the parent, sets Start (LT(1)).</summary>
        private T Enter<T>(ParserRuleContext? parent) where T : ParserRuleContext
        {
            var ctx = Factory<T>.Create(parent);
            parent?.AddChild(ctx);
            ctx.start = Lt1();
            return ctx;
        }

        /// <summary>Leaves a rule: sets Stop (LT(-1)).</summary>
        private T Exit<T>(T ctx) where T : ParserRuleContext
        {
            ctx.stop = _pos > 0 ? _tokens[_pos - 1] : null;
            if (_member != null && ReferenceEquals((ctx as XSharpParserRuleContext)?.XsNode, _member))
            {
                _member = _member.EnclosingMemberNode;
            }
            return ctx;
        }

        /// <summary>
        /// A left-recursive rule wraps the context built so far (ANTLR's PushNewRecursionContext): the previous context is moved
        /// under the new one, which keeps its Start.
        /// </summary>
        private T Wrap<T>(ParserRuleContext previous) where T : ParserRuleContext
        {
            var parent = (ParserRuleContext)previous.Parent;
            var ctx = Factory<T>.Create(parent);
            if (parent != null)
            {
                // the previous context is the parent's last child: the new one takes its place
                parent.RemoveLastChild();
                parent.AddChild(ctx);
            }
            previous.parent = ctx;
            ctx.AddChild(previous);
            ctx.start = previous.start;
            return ctx;
        }

        private IToken Lt1() => _pos < _tokens.Count ? _tokens[_pos] : _eof;

        /// <summary>
        /// Matches a token: adds the terminal over the stream token at the cursor, which must have the tree token's kind (a merged
        /// RSHIFT tree token matches the first of its two GT stream tokens, see <see cref="MatchPairFirst"/>). A separator of a
        /// separated list comes as a <see cref="GreenNode"/>.
        /// </summary>
        private IToken Match(ParserRuleContext ctx, GreenNode? token)
        {
            if (token == null || token.IsMissing)
            {
                throw new NotBridgedException("token", "no stream token for " + (token == null ? "an absent token" : (XsSyntaxKind)token.RawKind + " (missing)"));
            }
            if (_pos >= _tokens.Count)
            {
                throw new TokenMismatchException("tree token " + (XsSyntaxKind)token.RawKind + " after the last stream token");
            }
            var original = _tokens[_pos];
            if (original.Type != token.RawKind && !((XsSyntaxKind)token.RawKind == XsSyntaxKind.RSHIFT && original.Type == (int)XsSyntaxKind.GT))
            {
                throw new TokenMismatchException("tree token " + (XsSyntaxKind)token.RawKind + ", stream token " + original.Type + " '" + original.Text + "' line " + original.Line + " at ordinal " + _pos);
            }
            ctx.AddChild(original);
            _pos++;
            return original;
        }

        /// <summary>
        /// The tree token at the cursor stands for two stream tokens: the parser merges '>' '>' into RSHIFT (generic close vs
        /// shift) and ']' '[' into one RBRKT (the x][y dimensions, also with blanks between: "] ["); ANTLR keeps both.
        /// </summary>
        private bool IsMergedAtCursor(GreenNode token)
        {
            if (_pos + 1 >= _tokens.Count)
            {
                return false;
            }
            var first = _tokens[_pos];
            var second = _tokens[_pos + 1];
            var kind = (XsSyntaxKind)token.RawKind;
            return token.Width > first.Text.Length && token.Width >= first.Text.Length + second.Text.Length &&
                ((kind == XsSyntaxKind.RSHIFT && first.Type == (int)XsSyntaxKind.GT && second.Type == (int)XsSyntaxKind.GT) ||
                 (kind == XsSyntaxKind.RBRKT && first.Type == (int)XsSyntaxKind.RBRKT && second.Type == (int)XsSyntaxKind.LBRKT));
        }

        /// <summary>The first GT of a merged RSHIFT tree token (the parser merges the stream's two GT tokens into one).</summary>
        private IToken MatchPairFirst(ParserRuleContext ctx, GreenNode? token) => Match(ctx, token);

        /// <summary>The second token of a merged tree token (the second GT of RSHIFT, the '[' of "][" ): the next stream token.</summary>
        private IToken MatchPairSecond(ParserRuleContext ctx)
        {
            var original = _tokens[_pos];
            ctx.AddChild(original);
            _pos++;
            return original;
        }

        /// <summary>Matches an optional token; null when the token is absent.</summary>
        private IToken? MatchOpt(ParserRuleContext ctx, GreenNode? token)
            => token == null || token.IsMissing ? null : Match(ctx, token);

        private static bool Present(GreenNode? token) => token != null && !token.IsMissing;

        private static NotBridgedException Gap(GreenNode node, string reason = "no builder")
            => new NotBridgedException(((XsSyntaxKind)node.RawKind).ToString(), reason);

        private static NotBridgedException Gap(string kind, string reason)
            => new NotBridgedException(kind, reason);

        // ---------------------------------------------------------------- units

        /// <summary>
        /// Moves the cursor over the stream tokens of <paramref name="node"/> (a unit the bridge gave up on): one per real tree
        /// token, two for a merged one ('>' '>' as RSHIFT, ']' '[' as one RBRKT, also with blanks between); missing tokens, the
        /// zero-width OmittedExpressionToken and EOF stand for none.
        /// </summary>
        private void Skip(GreenNode node)
        {
            if (node.IsToken)
            {
                var kind = (XsSyntaxKind)node.RawKind;
                if (!node.IsMissing && kind != XsSyntaxKind.OmittedExpressionToken && kind != XsSyntaxKind.EndOfFileToken && _pos < _tokens.Count)
                {
                    _pos += IsMergedAtCursor(node) ? 2 : 1;
                }
                return;
            }
            for (int i = 0; i < node.SlotCount; i++)
            {
                var slot = node.GetSlot(i);
                if (slot != null)
                {
                    Skip(slot);
                }
            }
        }

        /// <summary>
        /// Builds one unit with <paramref name="build"/>; when it throws <see cref="NotBridgedException"/>, the partial result is
        /// dropped and a marker covering the node's tokens takes its place.
        /// </summary>
        private void Unit<T>(ParserRuleContext parent, GreenNode node, Func<T> build, Action<T> add, bool member) where T : ParserRuleContext
            => Unit(parent, node, build, add, (p, e) => (T)(member ? new NotBridgedMember(p, e.Kind, e.Reason) : (ParserRuleContext)new NotBridgedEntity(p, e.Kind, e.Reason)));

        /// <summary><see cref="Unit{T}(ParserRuleContext, GreenNode, Func{T}, Action{T}, bool)"/> with the marker of a member family (FoxPro, XBase++).</summary>
        private void Unit<T>(ParserRuleContext parent, GreenNode node, Func<T> build, Action<T> add, Func<ParserRuleContext, NotBridgedException, T> createMarker) where T : ParserRuleContext
        {
            int savedPos = _pos;
            int savedChildren = parent.ChildCount;
            var savedMember = _member;
            T built;
            try
            {
                built = build();
            }
            catch (NotBridgedException e)
            {
                while (parent.ChildCount > savedChildren)
                {
                    parent.RemoveLastChild();
                }
                _pos = savedPos;
                _member = savedMember;
                ParserRuleContext marker = createMarker(parent, e);
                parent.AddChild(marker);
                marker.start = Lt1();
                Skip(node);
                Exit(marker);
                NotBridged.Add((INotBridgedUnit)marker);
                add((T)marker);
                return;
            }
            add(built);
        }
    }
}
