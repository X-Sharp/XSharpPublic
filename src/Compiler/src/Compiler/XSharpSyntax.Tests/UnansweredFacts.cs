//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.Bridge;
using XP = LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The documented cases in which a side object (<see cref="XsNode"/>) leaves a fact to its context: the fact and the rule, as
    /// commented at the fact's <c>Tree*</c> method. Each rule is checked here on the context tree, not with the side object's own
    /// state, so a tree answer that goes missing in another case is not taken for a documented one. The one place for this list.
    /// </summary>
    internal static class UnansweredFacts
    {
        /// <summary>
        /// The pseudo fact of <see cref="IXNodeFacts.MarkEnclosingMemberHasUndeclared"/>, a method: the side object leaves it to the
        /// context when <see cref="XsNode.TryMarkTarget"/> is false.
        /// </summary>
        public const string MarkEnclosingMember = nameof(IXNodeFacts.MarkEnclosingMemberHasUndeclared);

        /// <summary>A documented case: the fact, the rule and the test of the rule.</summary>
        public sealed class Rule
        {
            public Rule(string fact, string description, Func<XsNode, bool> applies)
            {
                Fact = fact;
                Description = description;
                Applies = applies;
            }

            public string Fact { get; }
            public string Description { get; }
            public Func<XsNode, bool> Applies { get; }
            public override string ToString() => Fact + ": " + Description;
        }

        private const string NotADefine = "not a DEFINE: the context casts to vodefine and throws";
        private const string NotAnAccessMember = "not an access member: the context casts to accessMember and throws";
        private const string RefArguments = "a call with a REF, OUT, IN or @ argument, or DO ... WITH: the transformation sets the flag on the context";
        private const string CtorChainArguments = "the argument list of a constructor chain (SUPER(...), SELF(...)), registered without a role of its own";

        /// <summary>
        /// The rules, in the order of <see cref="XsNode.FactTable"/>. A fact the tree answers in every case has none.
        /// </summary>
        public static readonly Rule[] Rules =
        {
            new Rule(nameof(IXNodeFacts.SequencePointNode),
                "the enclosing context has no side object and is no plain wrapper: an expression list, a localvar, classvar, memvar or "
                + "vostruct member, a constructor chain, an access member, assignment or statement block built without an origin",
                n => n.ParentHasNoSideObject && n.Context.Parent is XSharpParserRuleContext p && IsBareSequencePointParent(p)),
            new Rule(nameof(IXNodeFacts.DeclaredParameterCount),
                "a member declaration whose context has no parameter list (a property, also an indexed one, an event, a DEFINE, ..., "
                + "or a function or method written without parentheses): the context throws",
                n => n.DeclaresMember && n.Context is XP.IMemberContext { Params: null }),
            new Rule(nameof(IXNodeFacts.EnclosingMemberData),
                "in a FoxPro main program, outside a member declaration: the transformation makes the function",
                InFoxMainProgram),
            new Rule(MarkEnclosingMember,
                "in a FoxPro main program, outside a member declaration: the transformation makes the function",
                InFoxMainProgram),
            new Rule(nameof(IXNodeFacts.FoxInheritableProperties), "a FoxPro DEFINE CLASS: the transformation fills the set on the context",
                n => n.Context is XP.FoxclassContext || n.Context.GetChild(0) is XP.FoxclassContext),
            new Rule(nameof(IXNodeFacts.MemberAccessNameText), NotAnAccessMember, n => n.Context is not XP.AccessMemberContext),
            new Rule(nameof(IXNodeFacts.CallHasRefArguments), RefArguments,
                n => n.Context is XP.MethodCallContext or XP.CtorCallContext or XP.ArrayAccessContext or XP.DoStmtContext && HasRefArguments(n.Context)),
            new Rule(nameof(IXNodeFacts.MethodCallHasRefArguments), RefArguments,
                n => n.Context is XP.MethodCallContext or XP.ArrayAccessContext && HasRefArguments(n.Context)),
            new Rule(nameof(IXNodeFacts.FoxAreaName), NotAnAccessMember, n => n.Context is not XP.AccessMemberContext),
            new Rule(nameof(IXNodeFacts.FoxFieldName), NotAnAccessMember, n => n.Context is not XP.AccessMemberContext),
            new Rule(nameof(IXNodeFacts.HasThisReference), NotAnAccessMember, n => n.Context is not XP.AccessMemberContext),
            new Rule(nameof(IXNodeFacts.FoxReceiverIsSimpleName), NotAnAccessMember, n => n.Context is not XP.AccessMemberContext),
            new Rule(nameof(IXNodeFacts.SelfOrParentMemberAccess),
                "a simple name in an access member without a side object (a qualified generic name)",
                n => n.Context is XP.SimpleNameContext && n.Context.Parent is XP.AccessMemberContext { XsNode: null }),
            new Rule(nameof(IXNodeFacts.IsNullPtrLiteral), CtorChainArguments,
                n => n.Context is XP.ArgumentListContext && n.Context.Parent is XP.ConstructorchainContext),
            new Rule(nameof(IXNodeFacts.IsNilLiteral), CtorChainArguments,
                n => n.Context is XP.ArgumentListContext && n.Context.Parent is XP.ConstructorchainContext),
            new Rule(nameof(IXNodeFacts.DefineName), NotADefine, n => n.Context is not XP.VodefineContext),
            new Rule(nameof(IXNodeFacts.DefineHasType), NotADefine, n => n.Context is not XP.VodefineContext),
        };

        /// <summary>The rule that documents an unanswered <paramref name="fact"/> of <paramref name="node"/>; null when none does.</summary>
        public static Rule? Find(string fact, XsNode node) => Rules.FirstOrDefault(r => r.Fact == fact && r.Applies(node));

        /// <summary>The enclosing rules a sequence point can go to that the bridge builds without an origin.</summary>
        private static bool IsBareSequencePointParent(XSharpParserRuleContext parent)
            => parent is XP.ExpressionListContext or XP.LocalvarContext or XP.ClassvarContext or XP.MemvarContext
                or XP.VostructmemberContext or XP.ConstructorchainContext or XP.AccessMemberContext
                or XP.AssignmentExpressionContext or XP.StatementBlockContext;

        /// <summary>In the statements of a FoxPro main program (the statement block of the file) and in no member declaration.</summary>
        private static bool InFoxMainProgram(XsNode n)
        {
            if (n.DeclaresMember || n.EnclosingMemberNode != null)
            {
                return false;
            }
            for (var c = n.Context; c != null; c = c.Parent as XSharpParserRuleContext)
            {
                if (c is XP.StatementBlockContext && c.Parent is XP.FoxsourceContext)
                {
                    return true;
                }
            }
            return false;
        }

        /// <summary>A call's own arguments: one with REF, OUT or IN, or an @ prefix; DO ... WITH.</summary>
        private static bool HasRefArguments(XSharpParserRuleContext call)
        {
            IList<XP.NamedArgumentContext>? args;
            switch (call)
            {
                case XP.MethodCallContext mc:
                    args = mc.ArgList?._Args;
                    break;
                case XP.CtorCallContext cc:
                    args = cc.ArgList?._Args;
                    break;
                case XP.ArrayAccessContext aa:
                    return aa.ArgList != null && aa.ArgList._Args.Any(a => a.Expr is XP.PrefixExpressionContext { Op.Type: XSharpLexer.ADDROF });
                case XP.DoStmtContext ds:
                    return ds.ArgList != null;
                default:
                    return false;
            }
            return args != null && args.Any(a => a.RefOut != null || a.Expr is XP.PrefixExpressionContext { Op.Type: XSharpLexer.ADDROF });
        }
    }
}
