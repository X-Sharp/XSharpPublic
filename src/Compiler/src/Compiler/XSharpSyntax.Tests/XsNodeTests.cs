//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree.Tree;
using XSharp.Syntax.Bridge;
using XSharp.Syntax.Shared;
using Xunit;
using XP = LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The side object of a bridged context (<see cref="XsNode"/>): one per context that has an origin, also when two contexts
    /// are built from one node.
    /// </summary>
    public class XsNodeTests
    {
        private const string Source = "CLASS C\r\nPUBLIC METHOD M() AS VOID\r\nEND CLASS\r\n";

        private static XSharpParserRuleContext Bridge(string source)
        {
            var fe = FrontEnd.Run(source, "xsnode.prg", LexParity.OptionsFor("VO", null, noStdDef: false));
            Assert.False(fe.NewError);
            var bridged = CompilerBridge.TryParse(fe.Tokens, fe.Options, new List<PragmaOption>(), out var reason, out _);
            Assert.True(bridged != null, reason);
            return bridged!;
        }

        private static IEnumerable<XSharpParserRuleContext> Contexts(IParseTree tree)
        {
            if (tree is XSharpParserRuleContext ctx)
            {
                yield return ctx;
            }
            for (int i = 0; i < tree.ChildCount; i++)
            {
                foreach (var child in Contexts(tree.GetChild(i)))
                {
                    yield return child;
                }
            }
        }

        [Fact]
        public void EveryOriginContext_HasItsOwnXsNode()
        {
            var contexts = Contexts(Bridge(Source)).Where(c => c.XsOrigin != null).ToList();
            Assert.NotEmpty(contexts);
            var seen = new HashSet<XsNode>();
            foreach (var ctx in contexts)
            {
                Assert.True(ctx.XsNode != null, ctx.GetType().Name + " has an origin but no XsNode");
                Assert.Same(ctx, ctx.XsNode!.Context);
                Assert.True(seen.Add(ctx.XsNode), ctx.GetType().Name + " shares its XsNode");            }
        }

        [Fact]
        public void SharedOrigin_TwoXsNodes()
        {
            var method = Contexts(Bridge(Source)).OfType<XP.MethodContext>().Single();
            var modifiers = method.Modifiers;
            Assert.NotNull(modifiers);
            Assert.NotNull(method.XsNode);
            Assert.NotNull(modifiers.XsNode);
            // both contexts are built from the method's node
            Assert.Same(method.XsOrigin!.Green, modifiers.XsOrigin!.Green);
            Assert.Equal(method.XsOrigin.Ordinal, modifiers.XsOrigin.Ordinal);
            Assert.NotSame(method.XsNode, modifiers.XsNode);
            Assert.Equal(XsRole.Node, method.XsNode!.Role);
            Assert.Equal(XsRole.Modifiers, modifiers.XsNode!.Role);
            Assert.Same(method, method.XsNode.Context);
            Assert.Same(modifiers, modifiers.XsNode.Context);
            // the class member around the method: a third context of the method's node
            var member = Assert.IsType<XP.ClsmethodContext>(method.Parent);
            Assert.Equal(XsRole.Member, member.XsNode!.Role);
            Assert.NotSame(method.XsNode, member.XsNode);
        }
    }
}
