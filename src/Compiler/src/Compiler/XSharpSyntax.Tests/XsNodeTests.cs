//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree.Tree;
using XSharp.Syntax.Bridge;
using XSharp.Syntax.Shared;
using Xunit;
using Core = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpTreeTransformationCore;
using XP = LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The side object of a bridged context (<see cref="XsNode"/>): one per context that has an origin, also when two contexts
    /// are built from one node; it is the XNode of the C# nodes the transformation generates from the context.
    /// Runs alone: a few generated nodes are shared by every tree (the cached empty parameter and argument lists), and a parse
    /// running in parallel (another mode) sets their XNode.
    /// </summary>
    [Collection(nameof(CompilerLexerEnvironmentCollection))]
    public class XsNodeTests
    {
        private const string Source = "CLASS C\r\nPUBLIC METHOD M() AS VOID\r\nEND CLASS\r\n";

        private static XSharpParserRuleContext Bridge(string source, string dialect = "VO")
        {
            var fe = FrontEnd.Run(source, "xsnode.prg", LexParity.OptionsFor(dialect, null, noStdDef: false));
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

        // ---------------------------------------------------------------- side-object access for the transformation

        private const string BinarySource = "FUNCTION F() AS INT\r\nRETURN 1 + 2\r\n";

        [Fact]
        public void Node_ReturnsTheChildsSideObject()
        {
            var binary = Contexts(Bridge(BinarySource)).OfType<XP.BinaryExpressionContext>().Single();
            var o = binary.XsOrigin!;
            var b = o.Red<BinaryExpressionSyntax>();
            // the primary around the literal: no side object of its own, a carrier
            var left = o.Context<XP.PrimaryExpressionContext>(b.Left);
            Assert.Null(left.XsNode);
            var carrier = o.Node(b.Left);
            Assert.NotNull(carrier);
            Assert.Same(left.XsCarrier, carrier);
            Assert.Same(left, carrier.Context);
            Assert.False(carrier.IsLinkTarget);
            Assert.Same(carrier, o.NodeOpt(b.Left));
            Assert.Same(binary.Right.XsCarrier, o.Node(b.Right));
            Assert.Null(o.NodeOpt(null));
            Assert.Equal((XsSyntaxKind)o.Green.RawKind, binary.XsNode!.Kind);
            Assert.True(binary.XsNode.IsLinkTarget);
            Assert.Equal((XsSyntaxKind)b.Left.Green.RawKind, carrier.Kind);
            // a child with a side object of its own: 1 + 2 + 3, the left operand of the outer '+' is the inner binary expression
            var outer = Contexts(Bridge("FUNCTION F() AS INT\r\nRETURN 1 + 2 + 3\r\n")).OfType<XP.BinaryExpressionContext>().First();
            var oo = outer.XsOrigin!;
            var inner = oo.Context<XP.BinaryExpressionContext>(oo.Red<BinaryExpressionSyntax>().Left);
            Assert.NotNull(inner.XsNode);
            Assert.Null(inner.XsCarrier);
            Assert.Same(inner.XsNode, oo.Node(oo.Red<BinaryExpressionSyntax>().Left));
        }

        [Fact]
        public void OwnNode_ReturnsTheRolesSideObject()
        {
            var method = Contexts(Bridge(Source)).OfType<XP.MethodContext>().Single();
            var o = method.XsOrigin!;
            var modifiers = o.OwnNode(XsRole.Modifiers);
            Assert.Same(method.Modifiers.XsNode, modifiers);
            Assert.NotSame(method.XsNode, modifiers);
            Assert.Same(method.Modifiers.XsNode, o.OwnNodeOpt(XsRole.Modifiers));
            Assert.Same(method.Parent is XSharpParserRuleContext member ? member.XsNode : null, o.OwnNode(XsRole.Member));
            Assert.Null(o.OwnNodeOpt(XsRole.FirstCondBlock));
        }

        [Fact]
        public void AttributesNode_ReturnsTheAttributesSideObject()
        {
            var method = Contexts(Bridge("CLASS C\r\n[Obsolete] PUBLIC METHOD M() AS VOID\r\nEND CLASS\r\n")).OfType<XP.MethodContext>().Single();
            var o = method.XsOrigin!;
            var m = o.Red<MethodDeclarationSyntax>();
            Assert.NotNull(method.Attributes?.XsNode);
            Assert.Same(method.Attributes!.XsNode, o.AttributesNode(m.AttributeLists));
            var plain = Contexts(Bridge(Source)).OfType<XP.MethodContext>().Single();
            Assert.Null(plain.XsOrigin!.AttributesNode(plain.XsOrigin.Red<MethodDeclarationSyntax>().AttributeLists));
        }

        [Fact]
        public void Node_ContextWithoutSideObject_IsACarrier()
        {
            // the end of statement of RETURN: registered, without a side object of its own
            var ret = Contexts(Bridge(BinarySource)).OfType<XP.ReturnStmtContext>().Single();
            var o = ret.XsOrigin!;
            var r = o.Red<ReturnStatementSyntax>();
            var eos = o.Context<XP.EosContext>(r.Eos);
            Assert.Null(eos.XsNode);
            Assert.Same(eos.XsCarrier, o.Node(r.Eos));
            Assert.False(eos.XsCarrier!.IsLinkTarget);
            // the carrier reads and writes its context's state
            IXLowerNode n = eos.XsCarrier;
            Assert.Same(eos.Start, n.Start);
            Assert.Same(eos.Stop, n.Stop);
            n.SetSequencePoint(ret.Start, ret.Stop);
            Assert.Equal(ret.Start.StartIndex, ((IXParseTree)eos).Position);
            AssertCarrierAnswersAsContext(eos.XsCarrier, eos);
            n.ClearSequencePoint();
            n.Start = ret.Start;
            Assert.Same(ret.Start, eos.Start);
            AssertCarrierAnswersAsContext(eos.XsCarrier, eos);
            n.SetSequencePoint();
            AssertCarrierAnswersAsContext(eos.XsCarrier, eos);
            // the facts check compares no facts of a carrier
            Assert.Null(XsFactsCheck.Compare(eos.XsCarrier));
            Assert.DoesNotContain(eos.XsCarrier, XsFactsCheck.SideObjects(ret));
            Assert.Contains(eos.XsCarrier, XsFactsCheck.Carriers(ret));
        }

        /// <summary>The carrier's own answers are its context's (position, sequence point and the other facts).</summary>
        private static void AssertCarrierAnswersAsContext(XsNode carrier, XSharpParserRuleContext context)
        {
            IXNodeFacts c = carrier;
            IXNodeFacts x = context;
            Assert.Equal(x.Position, c.Position);
            Assert.Equal(x.FullWidth, c.FullWidth);
            Assert.Equal(x.Line, c.Line);
            Assert.Equal(x.Column, c.Column);
            Assert.Equal(x.SourceFileName, c.SourceFileName);
            Assert.Same(x.SourceSymbol, c.SourceSymbol);
            Assert.Same(x.FirstToken, c.FirstToken);
            Assert.Same(x.SequencePointNode, c.SequencePointNode);
            Assert.Equal(x.SourceText, c.SourceText);
            Assert.Same(context.Start, ((IXLowerNode)carrier).Start);
            Assert.Same(context.Stop, ((IXLowerNode)carrier).Stop);
        }

        [Fact]
        public void Carrier_IsNotTheXNode()
        {
            var tree = Compile(BinarySource, XSharpDialect.VO, "xs");
            var xnodes = XNodes(tree);
            Assert.DoesNotContain(xnodes, x => x is XsNode { IsLinkTarget: false });
            // the primary around a literal has a carrier; its generated node links to the context, as before
            var primary = xnodes.OfType<XP.PrimaryExpressionContext>().FirstOrDefault(p => p.XsCarrier != null);
            Assert.NotNull(primary);
            var cs = (LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode)primary!.CsNode;
            Assert.Same(primary, cs.XNode);
            Assert.Same(primary, primary.XsCarrier!.LinkTarget());
            Assert.Same(primary, primary.LinkTarget());
        }

        [Fact]
        public void Carrier_KeepsCsNodeInSync()
        {
            var tree = Compile(BinarySource, XSharpDialect.VO, "xs");
            var primary = XNodes(tree).OfType<XP.PrimaryExpressionContext>().First(p => p.XsCarrier != null);
            var carrier = primary.XsCarrier!;
            var node = (LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode)primary.CsNode;
            Assert.Same(primary.CsNode, carrier.CsNode);
            var other = XNodes(tree).OfType<XsNode>().First(x => x.CsNode is LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode && !ReferenceEquals(x.CsNode, node));
            var otherNode = (LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode)other.CsNode;
            var otherXNode = otherNode.XNode;
            try
            {
                // Put on the context: the carrier has the same object, and the node links to the context
                primary.Put(otherNode);
                Assert.Same(otherNode, carrier.CsNode);
                Assert.Same(primary, otherNode.XNode);
                Assert.Null(XsFactsCheck.Compare(carrier));
                // Put on the carrier: the context has the same object, and the node still links to the context
                carrier.Put(node);
                Assert.Same(node, primary.CsNode);
                Assert.Same(primary, node.XNode);
                carrier.PutUnlinked(null);
                Assert.Null(primary.CsNode);
                carrier.PutUnlinked(node);
                Assert.Same(node, primary.CsNode);
            }
            finally
            {
                otherNode.XNode = otherXNode;
            }
        }

        [Fact]
        public void Node_SideObjectCreatedAfterTheRegistration()
        {
            // the calling convention of a signature is registered before the bridge gives it its side object
            var sig = Contexts(Bridge("FUNCTION F() AS INT STRICT\r\nRETURN 1\r\n")).OfType<XP.SignatureContext>().Single();
            var cc = sig.CallingConvention;
            Assert.NotNull(cc.XsNode);
            var o = sig.XsOrigin!;
            Assert.Same(cc.XsNode, o.Node(XsSignature.Of(o.Red<FunctionDeclarationSyntax>()).CallingConvention));
        }

        [Fact]
        public void SideObjectStart_WritesThrough()
        {
            var ret = Contexts(Bridge(BinarySource)).OfType<XP.ReturnStmtContext>().Single();
            var binary = Contexts(ret).OfType<XP.BinaryExpressionContext>().Single();
            IXLowerNode n = ret.XsNode!;
            var start = binary.Start;
            var stop = binary.Stop;
            Assert.NotSame(start, ret.Start);
            n.Start = start;
            Assert.Same(start, ret.Start);
            Assert.Same(start, n.Start);
            n.Stop = stop;
            Assert.Same(stop, ret.Stop);
            Assert.Same(stop, n.Stop);
            // the side object's facts see the moved tokens too
            var facts = (IXNodeFacts)ret.XsNode!;
            Assert.Same(start, facts.FirstToken);
            Assert.Equal(start.StartIndex, facts.Position);
            Assert.Equal(((IXParseTree)ret).FullWidth, facts.FullWidth);
            Assert.Null(XsFactsCheck.Compare(ret.XsNode!));
        }

        [Fact]
        public void SideObjectSequencePoint_WritesThrough()
        {
            var ret = Contexts(Bridge(BinarySource)).OfType<XP.ReturnStmtContext>().Single();
            var binary = Contexts(ret).OfType<XP.BinaryExpressionContext>().Single();
            IXLowerNode n = ret.XsNode!;
            IXParseTree context = ret;
            IXParseTree side = ret.XsNode!;
            n.SetSequencePoint(binary.Start, binary.Stop);
            Assert.Equal(binary.Start.StartIndex, context.Position);
            Assert.Equal(binary.Stop.StopIndex - binary.Start.StartIndex + 1, context.FullWidth);
            Assert.Equal(context.Position, side.Position);
            Assert.Equal(context.FullWidth, side.FullWidth);
            Assert.Null(XsFactsCheck.Compare(ret.XsNode!));
            n.ClearSequencePoint();
            Assert.Equal(ret.Start.StartIndex, context.Position);
            Assert.Equal(context.Position, side.Position);
            Assert.Equal(context.FullWidth, side.FullWidth);
            n.SetSequencePoint(binary.Start);
            Assert.Equal(context.Position, side.Position);
            Assert.Equal(context.FullWidth, side.FullWidth);
            Assert.Null(XsFactsCheck.Compare(ret.XsNode!));
            n.ClearSequencePoint();
            n.SetSequencePoint();
            Assert.Equal(ret.Start.StartIndex, context.Position);
            Assert.Equal(context.Position, side.Position);
            Assert.Equal(context.FullWidth, side.FullWidth);
            Assert.Null(XsFactsCheck.Compare(ret.XsNode!));
        }

        [Fact]
        public void PutList_OnSideObject_SetsTheContext()
        {
            var tree = Compile(FunctionSource, XSharpDialect.VO, "xs");
            var xsnode = XNodes(tree).OfType<XsNode>().First(x => x.CsNode is LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode);
            var cs = (LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode)xsnode.CsNode;
            var list = new LanguageService.CodeAnalysis.Syntax.InternalSyntax.SyntaxList<LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode>(cs);
            xsnode.Context.CsNode = null;
            xsnode.PutList(list);
            Assert.NotNull(xsnode.Context.CsNode);
            Assert.Equal(list, xsnode.Context.GetList<LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode>());
            Assert.Equal(list, xsnode.GetList<LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode>());
            Assert.Null(XsFactsCheck.Compare(xsnode));
        }

        [Fact]
        public void FactsCheck_ReportsAStaleCsNode()
        {
            var tree = Compile(FunctionSource, XSharpDialect.VO, "xs");
            var xsnodes = XNodes(tree).OfType<XsNode>().Where(x => x.CsNode != null).Distinct().ToList();
            var first = xsnodes.First();
            var other = xsnodes.First(x => !ReferenceEquals(x.CsNode, first.CsNode));
            Assert.Null(XsFactsCheck.Compare(first));
            var old = first.Context.CsNode;
            try
            {
                // a result written to the context alone (not through Put): the side object keeps the old one
                first.Context.CsNode = other.CsNode;
                Assert.StartsWith("CsNode at line " + first.Context.Start.Line + ": context ", XsFactsCheck.Compare(first));
            }
            finally
            {
                first.Context.CsNode = old;
            }
            Assert.Null(XsFactsCheck.Compare(first));
        }

        // ---------------------------------------------------------------- the XNode of the transformed nodes

        private const string FunctionSource = "FUNCTION F() AS INT\r\nLOCAL x := 1 AS INT\r\nRETURN x + 1\r\n";
        private const string MemvarSource = "MEMVAR m\r\nFUNCTION F()\r\nPRIVATE p := 1\r\nm := p\r\nRETURN m\r\n";
        private const string PartialAccessAssignSource =
            "PARTIAL CLASS C\r\nACCESS A AS INT\r\nRETURN 1\r\nEND CLASS\r\nPARTIAL CLASS C\r\nASSIGN A(v AS INT)\r\nEND CLASS\r\n";

        /// <summary>The parse options of a compile: the default parser mode of the command line (xs) or antlr.</summary>
        private static XSharpParseOptions CompileOptions(XSharpDialect dialect, string parserMode, bool memvars = false, bool fox2 = false)
        {
            var x = new XSharpSpecificCompilationOptions
            {
                Dialect = dialect,
                NoStdDef = true,
                MemVars = memvars,
                Fox2 = fox2,
                RuntimeAssemblies = dialect == XSharpDialect.Core ? RuntimeAssemblies.None : RuntimeAssemblies.XSharpCore | RuntimeAssemblies.XSharpRT,
                ParserMode = parserMode,
                LexerMode = parserMode == "antlr" ? "antlr" : "native",
            };
            return (XSharpParseOptions)XSharpParseOptions.Default.WithXSharpSpecificOptions(x);
        }

        /// <summary>The tree of a full parse and transformation (XSharpLanguageParser) of one file.</summary>
        private static LanguageService.CodeAnalysis.SyntaxTree Compile(string source, XSharpDialect dialect, string parserMode, bool memvars = false, bool fox2 = false)
            => SyntaxFactory.ParseSyntaxTree(source, CompileOptions(dialect, parserMode, memvars, fox2), "xsnode.prg");

        /// <summary>The XNode of every node and token of the tree (its own, not the inherited one of a red node).</summary>
        private static List<IXParseTree> XNodes(LanguageService.CodeAnalysis.SyntaxTree tree)
        {
            var result = new List<IXParseTree>();
            foreach (var item in tree.GetRoot().DescendantNodesAndTokensAndSelf(descendIntoTrivia: true))
            {
                var green = item.IsNode ? item.AsNode()!.Green : item.AsToken().Node;
                if (green is LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode cs && cs.XNode != null)
                {
                    result.Add(cs.XNode);
                }
            }
            return result;
        }

        /// <summary>The transformed tree (normalized text), the sorted diagnostic codes and the tree of the compiler generated code.</summary>
        private static string Transformed(string source, XSharpDialect dialect, string parserMode)
        {
            var tree = Compile(source, dialect, parserMode);
            var codes = tree.GetDiagnostics().Select(d => d.Id).OrderBy(c => c, System.StringComparer.Ordinal);
            var generated = Generated(tree, dialect, parserMode);
            return tree.GetRoot().NormalizeWhitespace().ToFullString() + "\n" + string.Join(",", codes) + "\n"
                + (generated?.GetRoot().NormalizeWhitespace().ToFullString() ?? "<no generated code>");
        }

        /// <summary>The tree of the compiler generated code for one file (XSharpCompilerGeneratedCode), null when there is none.</summary>
        private static LanguageService.CodeAnalysis.SyntaxTree? Generated(LanguageService.CodeAnalysis.SyntaxTree tree, XSharpDialect dialect, string parserMode)
            => LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpLanguageParser.ProcessTrees(new[] { tree }, CompileOptions(dialect, parserMode));

        private static void AssertLinkedToXsNodes(LanguageService.CodeAnalysis.SyntaxTree tree)
        {
            var xnodes = XNodes(tree);
            Assert.Contains(xnodes, x => x is XsNode);
            foreach (var x in xnodes)
            {
                Assert.False(x is XSharpParserRuleContext { XsNode: not null }, x.GetType().Name + " is linked instead of its XsNode");
            }
        }

        /// <summary>The diagnostics of the parse and transformation as "code line,column" (1 based), in the order of the source.</summary>
        private static string Diagnostics(string source, XSharpDialect dialect, string parserMode)
            => string.Join("; ", Compile(source, dialect, parserMode).GetDiagnostics()
                .Select(d => (d.Id, Start: d.Location.GetLineSpan().StartLinePosition))
                .OrderBy(d => d.Start.Line).ThenBy(d => d.Start.Character).ThenBy(d => d.Id, System.StringComparer.Ordinal)
                .Select(d => d.Id + " " + (d.Start.Line + 1) + "," + (d.Start.Character + 1)));

        /// <summary>'...' before another parameter is an error in every parameter list, also in the one of a property or indexer.</summary>
        [Theory]
        [InlineData("METHOD M(a AS INT, ..., b AS INT) AS INT\r\nRETURN 1", "XS0257 2,20")]
        [InlineData("PROPERTY P[a AS INT, ..., b AS INT] AS INT GET 1", "XS0257 2,22")]
        [InlineData("PROPERTY SELF[a AS INT, ..., b AS INT] AS INT GET 1", "XS0257 2,25")]
        [InlineData("PROPERTY P(a AS INT, ..., b AS INT) AS INT GET 1", "XS9119 2,11; XS0257 2,22")]
        [InlineData("PROPERTY P[..., ...] AS INT GET 1", "XS0257 2,12")]
        [InlineData("PROPERTY P[a AS INT, ...] AS INT GET 1", "")]
        [InlineData("PROPERTY P[...] AS INT GET 1", "")]
        public void EllipsisNotLast_SameDiagnosticsAsAntlr(string member, string expected)
        {
            var source = "CLASS C\r\n" + member + "\r\nEND CLASS\r\n";
            Assert.Equal(expected, Diagnostics(source, XSharpDialect.Core, "antlr"));
            Assert.Equal(expected, Diagnostics(source, XSharpDialect.Core, "xs"));
        }

        /// <summary>The errors for an expression inside an interpolated string are at its location in the source.</summary>
        [Theory]
        [InlineData("i\"{PCount()}\"", "XS9010 3,7")]
        [InlineData("i\"{1 + _GetMParam(1)}\"", "XS9010 3,11")]
        [InlineData("i\"{1} {PCount()} {PCount()}\"", "XS9010 3,11; XS9010 3,22")]
        [InlineData("i\"a \"\" b {PCount()}\"", "XS9010 3,14")]
        [InlineData("ei\"\\t\\\"b\\\" {PCount()}\"", "XS9010 3,16")]
        [InlineData("1 + ;\r\n  i\"{PCount()}\"", "XS9010 4,6")]
        public void InterpolatedString_SameDiagnosticsAsAntlr(string expression, string expected)
        {
            var source = "FUNCTION F() AS VOID\r\nLOCAL s AS USUAL\r\ns:=" + expression + "\r\nRETURN\r\n";
            Assert.Equal(expected, Diagnostics(source, XSharpDialect.VO, "antlr"));
            Assert.Equal(expected, Diagnostics(source, XSharpDialect.VO, "xs"));
        }

        /// <summary>a#b is a comparison, not a symbol behind a, also inside an interpolated string (the lexer compares positions).</summary>
        [Fact]
        public void InterpolatedString_NotEqual_SameTransformedTree()
        {
            const string source = "FUNCTION F(a AS INT, b AS INT) AS STRING\r\nRETURN i\"{a#b} {(a)#b}\"\r\n";
            var expected = Transformed(source, XSharpDialect.VO, "antlr");
            Assert.Contains("a != b", expected);
            Assert.Equal(expected, Transformed(source, XSharpDialect.VO, "xs"));
        }

        [Fact]
        public void Transformed_XNodeIsXsNode()
        {
            AssertLinkedToXsNodes(Compile(FunctionSource, XSharpDialect.VO, "xs"));
        }

        [Fact]
        public void Memvar_DirectXNode_IsXsNode()
        {
            AssertLinkedToXsNodes(Compile(MemvarSource, XSharpDialect.VO, "xs", memvars: true));
        }

        [Fact]
        public void Unregistered_And_Terminal_Unchanged()
        {
            Assert.Contains(XNodes(Compile(FunctionSource, XSharpDialect.VO, "xs")), x => x is XTerminalNodeImpl);
            var terminal = new XTerminalNodeImpl(new XSharpToken(XSharpLexer.ID, "x"));
            Assert.Same(terminal, terminal.LinkTarget());
            Assert.Null(terminal.ContextOf());
            var unregistered = new XSharpParserRuleContext();
            Assert.Same(unregistered, unregistered.LinkTarget());
            Assert.Same(unregistered, unregistered.ContextOf());
            Assert.Null(((IXParseTree?)null).LinkTarget());
            Assert.Null(((IXParseTree?)null).ContextOf());
            var registered = Contexts(Bridge(Source)).OfType<XP.MethodContext>().Single();
            Assert.Same(registered.XsNode, registered.LinkTarget());
            Assert.Same(registered.XsNode, registered.XsNode!.LinkTarget());
            Assert.Same(registered, registered.ContextOf());
            Assert.Same(registered, registered.XsNode.ContextOf());
        }

        [Fact]
        public void XSource_IsTheSourceContext()
        {
            var root = (LanguageService.CodeAnalysis.XSharp.Syntax.CompilationUnitSyntax)Compile(FunctionSource, XSharpDialect.VO, "xs").GetRoot();
            // the source context has no side object today (the bridge gives it no origin); XSource is the context either way
            var xnode = ((LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode)root.Green).XNode;
            Assert.IsType<XP.SourceContext>(root.XSource);
            Assert.Same(xnode.ContextOf(), root.XSource);
        }

        [Fact]
        public void Fallback_NoXsNode()
        {
            var xnodes = XNodes(Compile(FunctionSource, XSharpDialect.VO, "antlr"));
            Assert.NotEmpty(xnodes);
            Assert.DoesNotContain(xnodes, x => x is XsNode);
            Assert.DoesNotContain(xnodes, x => x is XSharpParserRuleContext { XsNode: not null });
        }

        [Fact]
        public void Put_SetsCsNodeOnContextAndXsNode()
        {
            var tree = Compile(FunctionSource, XSharpDialect.VO, "xs");
            foreach (var xsnode in XNodes(tree).OfType<XsNode>())
            {
                Assert.NotNull(xsnode.CsNode);
                Assert.NotNull(xsnode.Context.CsNode);
            }
        }

        /// <summary>
        /// The transformation and the compiler generated code type-test the XNode of a generated node against a context type (a
        /// partial class, an old style assignment, an address-of argument, the argument of Chr()); with the XsNode as XNode they look
        /// at its context: the same output as with ANTLR.
        /// </summary>
        [Theory]
        [InlineData(XSharpDialect.VO, "PARTIAL CLASS C\r\nEXPORT a AS INT\r\nEND CLASS\r\n")]
        [InlineData(XSharpDialect.VO, PartialAccessAssignSource)]
        [InlineData(XSharpDialect.Vulcan, PartialAccessAssignSource)]
        [InlineData(XSharpDialect.VO, "FUNCTION F() AS VOID\r\nLOCAL x AS INT\r\nx = 1\r\nRETURN\r\n")]
        [InlineData(XSharpDialect.Core, "FUNCTION F() AS VOID\r\nLOCAL x AS INT\r\nx = 1\r\nRETURN\r\n")]
        [InlineData(XSharpDialect.VO, "FUNCTION F() AS VOID\r\nLOCAL x AS INT\r\nLOCAL y AS LOGIC\r\ny = x = 1\r\nRETURN\r\n")]
        [InlineData(XSharpDialect.VO, "FUNCTION F(i REF INT) AS VOID\r\nFUNCTION G() AS VOID\r\nLOCAL i AS INT\r\nF(@i)\r\nRETURN\r\n")]
        [InlineData(XSharpDialect.VO, "FUNCTION F() AS STRING\r\nRETURN Chr(65)\r\n")]
        public void TypeTestedXNode_SameAsAntlr(XSharpDialect dialect, string source)
        {
            Assert.Equal(Transformed(source, dialect, "antlr"), Transformed(source, dialect, "xs"));
        }

        /// <summary>
        /// The FoxPro CAST becomes the same runtime call as with ANTLR, and an unknown type name the same error. (The text of a
        /// generated string literal has no quotes.)
        /// </summary>
        [Theory]
        [InlineData("CAST(x AS C)", "__FoxCast(x, C, -1, -1)")]
        [InlineData("CAST(x AS N(10, 2) NOT NULL)", "__FoxCast(x, N, 10, 2)")]
        [InlineData("CAST(x AS VARCHAR(5) NULL)", "__FoxCast(x, VARCHAR, 5, -1)")]
        [InlineData("CAST(x AS (y))", "__FoxCast(x, y, -1, -1)")]
        [InlineData("CAST(CAST(x AS C(5)) AS I)", "__FoxCast(__FoxCast(x, C, 5, -1), I, -1, -1)")]
        [InlineData("CAST(x AS FOO)", "XS9103")]
        public void FoxCast_SameAsAntlr(string cast, string expected)
        {
            var source = "FUNCTION F(x, y)\r\nRETURN " + cast + "\r\n";
            var transformed = Transformed(source, XSharpDialect.FoxPro, "xs");
            Assert.Contains(expected, transformed);
            Assert.Equal(Transformed(source, XSharpDialect.FoxPro, "antlr"), transformed);
        }

        /// <summary>An OUT argument that declares a variable with the FoxPro M. prefix: the same declaration as with ANTLR, and still a call.</summary>
        [Theory]
        [InlineData("f(OUT m.y AS INT)", "f(out int y)")]
        [InlineData("f(OUT VAR m.y)", "f(out Xs$var y)")]
        [InlineData("Cast(OUT m.y AS INT)", "Cast(out int y)")]
        public void FoxOutArgumentWithMPrefix_SameAsAntlr(string call, string expected)
        {
            var source = "FUNCTION F(x)\r\nx := " + call + "\r\nRETURN m.y\r\n";
            var transformed = Transformed(source, XSharpDialect.FoxPro, "xs");
            Assert.Equal(Transformed(source, XSharpDialect.FoxPro, "antlr"), transformed);
            Assert.Contains(expected, transformed);
        }

        /// <summary>
        /// FoxPro with /fox2: name(1) behind FIELD->, and with the memvar option behind MEMVAR->, is an element of the array in the field or
        /// memvar, as with ANTLR, no call or variable in a work area FIELD or MEMVAR.
        /// </summary>
        [Theory]
        [InlineData("x := MEMVAR->arr(1)", "x = Xs$MemVar->arr(1);")]
        [InlineData("_MEMVAR->arr(1) := 5", "Xs$MemVar->arr(1) = 5;")]
        [InlineData("x := MEMVAR->arr", "x = Xs$MemVar->arr;")]
        [InlineData("x := MEMVAR->cust->arr(1)", "__AreaEval")]
        [InlineData("x := FIELD->cust->arr(1)", "x = cust->arr(1);")]
        [InlineData("x := FIELD->arr(1)", "x = Xs$Field->arr(1);")]
        [InlineData("FIELD->cust->arr(1) := 5", "cust->arr(1) = 5;")]
        public void FoxFieldArrayElement_SameAsAntlr(string statement, string expected)
        {
            var source = "FUNCTION F(x)\r\n" + statement + "\r\nRETURN x\r\n";
            string Text(string mode) => Compile(source, XSharpDialect.FoxPro, mode, memvars: true, fox2: true).GetRoot().NormalizeWhitespace().ToFullString();
            var transformed = Text("xs");
            Assert.Equal(Text("antlr"), transformed);
            Assert.Contains(expected, transformed);
        }

        [Fact]
        public void CompilerGeneratedCode_StillSeesPartialClass()
        {
            // ACCESS and ASSIGN in two parts of a partial class: the compiler generated code joins them into one property
            var tree = Compile(PartialAccessAssignSource, XSharpDialect.VO, "xs");
            AssertLinkedToXsNodes(tree);
            var generated = Generated(tree, XSharpDialect.VO, "xs");
            Assert.NotNull(generated);
            var text = generated!.GetRoot().NormalizeWhitespace().ToFullString();
            Assert.Contains("A$Access()", text);
            Assert.Contains("A$Assign(value)", text);
        }

        // ---------------------------------------------------------------- xs-facts: the side objects' facts against the contexts'

        private const string DefineSource = "DEFINE X := 1\r\n";

        /// <summary>The console output of a parse in xs-facts mode (and the parser log, when <paramref name="log"/> is given).</summary>
        private static string ParseFacts(string source, string? log = null)
        {
            var x = new XSharpSpecificCompilationOptions
            {
                Dialect = XSharpDialect.VO,
                NoStdDef = true,
                RuntimeAssemblies = RuntimeAssemblies.XSharpCore | RuntimeAssemblies.XSharpRT,
                ParserMode = "xs-facts",
                LexerMode = "native",
                ParserLog = log ?? string.Empty,
            };
            var output = new System.IO.StringWriter();
            var options = ((XSharpParseOptions)XSharpParseOptions.Default.WithXSharpSpecificOptions(x)).WithOutput(output);
            SyntaxFactory.ParseSyntaxTree(source, options, "facts.prg");
            return output.ToString();
        }

        /// <summary>A planted tree answer: the opposite of the context's IsDefine.</summary>
        private static object? WrongIsDefine(string fact, XsNode node)
            => fact == nameof(IXNodeFacts.IsDefine) ? !((IXNodeFacts)node.Context).IsDefine : null;

        [Fact]
        public void XsFacts_ReportsAPlantedDifference()
        {
            try
            {
                XsNode.TestOverride = WrongIsDefine;
                var output = ParseFacts(DefineSource);
                Assert.Contains("facts.prg: parser: fact differs: IsDefine at line 1: context ", output);
            }
            finally
            {
                XsNode.TestOverride = null;
            }
            Assert.DoesNotContain("fact differs", ParseFacts(DefineSource));
        }

        [Fact]
        public void XsFacts_LogsTheDifference()
        {
            var log = System.IO.Path.Combine(System.IO.Path.GetTempPath(), "parser-facts-" + System.Guid.NewGuid().ToString("N") + ".log");
            try
            {
                XsNode.TestOverride = WrongIsDefine;
                ParseFacts(DefineSource, log);
                var lines = System.IO.File.ReadAllLines(log);
                Assert.NotEmpty(lines);
                Assert.All(lines, l => Assert.StartsWith("facts.prg|fact differs: IsDefine at line ", l));
            }
            finally
            {
                XsNode.TestOverride = null;
                System.IO.File.Delete(log);
            }
        }

        [Fact]
        public void XsFacts_SameOutputAsXs()
        {
            Assert.Equal(Transformed(FunctionSource, XSharpDialect.VO, "xs"), Transformed(FunctionSource, XSharpDialect.VO, "xs-facts"));
            AssertLinkedToXsNodes(Compile(FunctionSource, XSharpDialect.VO, "xs-facts"));
        }

        [Fact]
        public void Compare_SameAnswers_Null()
        {
            foreach (var ctx in Contexts(Bridge(Source)).Where(c => c.XsNode != null))
            {
                Assert.Null(XsFactsCheck.Compare(ctx.XsNode!));
            }
        }

        [Fact]
        public void Compare_ThrowingTreeAnswer_IsADifference()
        {
            var method = Contexts(Bridge(Source)).OfType<XP.MethodContext>().Single();
            try
            {
                XsNode.TestOverride = (fact, node) => fact == nameof(IXNodeFacts.IsMethodDeclaration) ? throw new System.InvalidOperationException() : null;
                Assert.Equal("IsMethodDeclaration at line 2: context true vs tree throws InvalidOperationException", XsFactsCheck.Compare(method.XsNode!));
            }
            finally
            {
                XsNode.TestOverride = null;
            }
        }

        [Fact]
        public void Compare_NodeAnswers_ByContext()
        {
            // a tree answer that is the side object of the context's answer is the same answer
            var method = Contexts(Bridge(Source)).OfType<XP.MethodContext>().Single();
            var facts = (IXNodeFacts)method;
            var spNode = facts.SequencePointNode;
            Assert.NotNull(spNode);
            try
            {
                XsNode.TestOverride = (fact, node) => fact == nameof(IXNodeFacts.SequencePointNode) ? spNode.LinkTarget() : null;
                Assert.Null(XsFactsCheck.Compare(method.XsNode!));
                XsNode.TestOverride = (fact, node) => fact == nameof(IXNodeFacts.SequencePointNode) ? method.Modifiers.XsNode : null;
                Assert.StartsWith("SequencePointNode at line 2: context ", XsFactsCheck.Compare(method.XsNode!));
            }
            finally
            {
                XsNode.TestOverride = null;
            }
        }

        [Fact]
        public void Facts_UseTheTreeAnswer_CheckStillComparesWithTheContext()
        {
            var define = Contexts(Bridge(DefineSource)).OfType<XP.VodefineContext>().Single();
            var facts = (IXNodeFacts)define.XsNode!;
            Assert.True(facts.IsDefine);
            Assert.Null(XsFactsCheck.Compare(define.XsNode!));
            try
            {
                // a planted tree answer: the side object answers with it, not with its context, and the check still reports it
                XsNode.TestOverride = WrongIsDefine;
                Assert.False(facts.IsDefine);
                Assert.True(((IXNodeFacts)define).IsDefine);
                Assert.Equal("IsDefine at line 1: context true vs tree false", XsFactsCheck.Compare(define.XsNode!));
            }
            finally
            {
                XsNode.TestOverride = null;
            }
        }

        [Fact]
        public void Facts_Unanswered_TheContextAnswers()
        {
            // a call with a REF argument: the transformation sets the flag on the context, the tree leaves the fact to it
            var call = Contexts(Bridge("FUNCTION F(x)\r\nFoo(REF x)\r\nRETURN NIL\r\n")).OfType<XP.MethodCallContext>().Single();
            var xsnode = call.XsNode!;
            var tree = XsNode.FactTable.Single(f => f.Name == nameof(IXNodeFacts.CallHasRefArguments)).Tree;
            Assert.False(xsnode.TryTreeAnswer(nameof(IXNodeFacts.CallHasRefArguments), tree, out _));
            var facts = (IXNodeFacts)xsnode;
            call.HasRefArguments = true;
            Assert.True(facts.CallHasRefArguments);
            call.HasRefArguments = false;
            Assert.False(facts.CallHasRefArguments);
        }

        // ---------------------------------------------------------------- the facts from the new tree: position

        /// <summary>
        /// Sources for the position facts: declarations with attributes, modifiers, signatures and members (the contexts of one node in
        /// other roles), statements with and without sequence points, expressions of every kind of parent, empty rules (an empty
        /// argument list), merged tokens (<c>&gt;&gt;</c>), a UDC and a DEFINE.
        /// </summary>
        private static readonly (XSharpDialect Dialect, string Source)[] PositionSources =
        {
            (XSharpDialect.VO, "[assembly: System.CLSCompliant(TRUE)]\r\nDEFINE X := 1\r\nSTATIC DEFINE Y := 2 AS INT\r\nGLOBAL g := 1 AS INT\r\n" +
                "[Obsolete] PUBLIC FUNCTION F(a AS INT, b := 2 AS INT) AS INT STRICT\r\nLOCAL x := a + b * 2, y AS INT\r\nVAR z := F(1)\r\n" +
                "IF x > 1 .AND. IIF(y == 0, TRUE, FALSE)\r\n    x := y := (x + 1)\r\nELSEIF x < 0\r\n    x++\r\nENDIF\r\n" +
                "DO CASE\r\nCASE x == 1\r\n    y := 2\r\nOTHERWISE\r\n    y := 3\r\nENDCASE\r\n" +
                "FOR VAR i := 1 TO 10\r\n    x += i\r\nNEXT\r\nWHILE x > 0\r\n    x--\r\nENDDO\r\nRETURN x\r\n"),
            (XSharpDialect.VO, "CLASS C INHERIT System.Object\r\n    PROTECT fld := 1 AS INT\r\n    EXPORT a, b AS STRING\r\n" +
                "    CONSTRUCTOR(n AS INT)\r\n        SUPER()\r\n        SELF:fld := n\r\n    RETURN\r\n" +
                "    [Obsolete] PUBLIC VIRTUAL METHOD M(o AS OBJECT) AS System.Collections.Generic.List<System.Collections.Generic.List<INT>>\r\n" +
                "        LOCAL l := System.Collections.Generic.List<System.Collections.Generic.List<INT>>{} AS System.Collections.Generic.List<System.Collections.Generic.List<INT>>\r\n" +
                "        LOCAL d := System.EventHandler{SELF, @H()} AS System.EventHandler\r\n" +
                "        LOCAL q := FROM n IN <INT>{1, 2} WHERE n > 1 SELECT n\r\n" +
                "        LOCAL cb := {|p| p + 1}\r\n        l:Add(System.Collections.Generic.List<INT>{})\r\n        SELF:M(NULL):Clear()\r\n    RETURN l\r\n" +
                "    METHOD H(s AS OBJECT, e AS System.EventArgs) AS VOID\r\n    PROPERTY P AS INT GET fld SET fld := VALUE\r\n" +
                "    ACCESS A2 AS INT\r\n    RETURN fld\r\n    ASSIGN A2(v AS INT)\r\n    fld := v\r\n    OPERATOR +(x AS C, y AS C) AS C\r\n    RETURN x\r\n" +
                "    DESTRUCTOR()\r\n    RETURN\r\nEND CLASS\r\n"),
            (XSharpDialect.VO, "#command MYCMD <x> => QOut(<x>)\r\n#define TWO 2\r\nFUNCTION G() AS VOID STRICT\r\nMYCMD TWO\r\nQOut()\r\nRETURN\r\n"),
            // name prefixes (nameDot), explicit interfaces, calling conventions, TRY and BEGIN SEQUENCE, lambdas and codeblocks
            (XSharpDialect.VO, "CLASS N1.N2.D IMPLEMENTS System.IDisposable\r\n    METHOD System.IDisposable.Dispose() AS VOID\r\n" +
                "    LOCAL f := {x AS INT => x * 2} AS System.Func<INT, INT>\r\n    LOCAL c := {|a, b| QOut(a), a + b}\r\n" +
                "    TRY\r\n        f(1)\r\n    CATCH e AS System.Exception\r\n        QOut(e:Message)\r\n    FINALLY\r\n        QOut()\r\n    END TRY\r\n" +
                "    BEGIN SEQUENCE\r\n        Eval(c, 1, 2)\r\n    RECOVER USING u\r\n        QOut(u)\r\n    END SEQUENCE\r\n    RETURN\r\n" +
                "    METHOD Old(p) CLIPPER\r\n    RETURN p\r\nEND CLASS\r\n"),
            // anonymous methods (parameter list and code) and a join with INTO (a rule keyed by its first token)
            (XSharpDialect.VO, "FUNCTION AM() AS VOID\r\n    LOCAL f := DELEGATE(x AS INT) { x * 2 } AS System.Func<INT, INT>\r\n" +
                "    LOCAL a := DELEGATE(x AS INT) { QOut(x), x := 1 } AS System.Action<INT>\r\n" +
                "    LOCAL g := DELEGATE(x AS INT) {\r\n        RETURN x * 3\r\n    } AS System.Func<INT, INT>\r\n" +
                "    LOCAL q := FROM i IN <INT>{1, 2} JOIN j IN <INT>{2, 3} ON i EQUALS j INTO g2 SELECT g2\r\n    RETURN\r\n"),
            // declaration expressions (VAR (a, b) := ...), a VOSTRUCT member with dimensions
            (XSharpDialect.VO, "VOSTRUCT S1\r\n    MEMBER DIM b[4] AS BYTE\r\nFUNCTION DX() AS VOID\r\n    VAR (p, q) := (1, 2)\r\n    LOCAL (r AS INT, s AS INT) := (3, 4)\r\n    RETURN\r\n"),
            // XBase++: a class with ACCESS ASSIGN methods (xppaccessors), class variables and an inline method
            (XSharpDialect.XPP, "CLASS XC\r\nEXPORTED:\r\n    VAR v\r\n    ACCESS ASSIGN METHOD Val\r\n    INLINE METHOD Twice(n)\r\n        RETURN n * 2\r\nENDCLASS\r\n" +
                "METHOD XC:Val(n)\r\n    IF PCount() > 0\r\n        ::v := n\r\n    ENDIF\r\nRETURN ::v\r\n"),
            // FoxPro: variables written with M.
            (XSharpDialect.FoxPro, "FUNCTION FX(aFiles AS ARRAY) AS LOGIC\r\n    LOCAL M.lcFile AS USUAL\r\n    FOR EACH M.lcFile IN aFiles\r\n        QOut(M.lcFile)\r\n    ENDFOR\r\n    RETURN .T.\r\n"),
        };

        /// <summary>
        /// Compiles <paramref name="sources"/> (parse and transformation, which sets the sequence points), and for every side object
        /// asserts that the tree answers <paramref name="fact"/> and that no fact answered from the tree differs from its context's.
        /// </summary>
        private static void AssertTreeEqualsContext(string fact, params (XSharpDialect Dialect, string Source)[] sources)
            => AssertTreeEqualsContext(fact, null, sources);

        /// <summary>
        /// <see cref="AssertTreeEqualsContext(string, (XSharpDialect, string)[])"/>, where <paramref name="staysWithContext"/> names the
        /// side objects whose fact is answered by the context (null: none).
        /// </summary>
        private static void AssertTreeEqualsContext(string fact, System.Func<XsNode, bool>? staysWithContext, params (XSharpDialect Dialect, string Source)[] sources)
        {
            var tree = XsNode.FactTable.Single(f => f.Name == fact).Tree;
            foreach (var (dialect, source) in sources)
            {
                var root = (LanguageService.CodeAnalysis.XSharp.Syntax.CompilationUnitSyntax)Compile(source, dialect, "xs").GetRoot();
                // the source context (foxsource in FoxPro)
                var xnode = ((LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode)root.Green).XNode;
                var xsnodes = XsFactsCheck.SideObjects((xnode as XsNode)?.Context ?? xnode as IParseTree).ToList();
                Assert.True(xsnodes.Count > 0, "not bridged: " + source);
                foreach (var xsnode in xsnodes)
                {
                    var what = xsnode.Context.GetType().Name + "/" + xsnode.Role + " at line " + xsnode.Context.Start.Line;
                    // SequencePointNode stays with the context below an enclosing rule without a side object, except the plain
                    // wrappers (primaryExpression, entity) that take no sequence point
                    bool mayStayWithContext = fact == nameof(IXNodeFacts.SequencePointNode) && xsnode.ParentHasNoSideObject
                        && !(xsnode.Context.Parent is XP.PrimaryExpressionContext or XP.EntityContext);
                    if (staysWithContext != null)
                    {
                        // exactly the named side objects stay with the context
                        mayStayWithContext = staysWithContext(xsnode);
                        Assert.True(mayStayWithContext != xsnode.TryTreeAnswer(fact, tree, out _), fact + (mayStayWithContext ? " answered" : " not answered") + " from the tree: " + what);
                    }
                    Assert.True(mayStayWithContext || xsnode.TryTreeAnswer(fact, tree, out _), fact + " not answered from the tree: " + what);
                    var difference = XsFactsCheck.Compare(xsnode);
                    Assert.True(difference == null, difference + " (" + what + ", '" + xsnode.Context.GetText() + "', " + dialect + ")");
                }
            }
        }

        [Fact]
        public void Position_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXParseTree.Position), PositionSources);

        [Fact]
        public void FullWidth_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXParseTree.FullWidth), PositionSources);

        [Fact]
        public void SourceFileName_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXParseTree.SourceFileName), PositionSources);

        [Fact]
        public void Line_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXParseTree.Line), PositionSources);

        [Fact]
        public void Column_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXParseTree.Column), PositionSources);

        [Fact]
        public void SourceSymbol_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXParseTree.SourceSymbol), PositionSources);

        [Fact]
        public void FirstToken_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.FirstToken), PositionSources);

        [Fact]
        public void SequencePointNode_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.SequencePointNode), PositionSources);

        [Fact]
        public void SourceText_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.SourceText), PositionSources);

        [Fact]
        public void IsScript_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.IsScript), PositionSources);

        [Fact]
        public void IsDefine_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.IsDefine), PositionSources);

        // ---------------------------------------------------------------- the facts from the new tree: member info

        /// <summary>
        /// Sources for the member info facts: every member declaration (each with and without a parameter list where it can have one),
        /// the class member wrappers around them, local functions, members nested in members (accessors) and the parts of a declaration
        /// that are contexts of their own (signature, modifiers, calling convention, attributes); with the position sources.
        /// </summary>
        private static readonly (XSharpDialect Dialect, string Source)[] MemberSources = PositionSources.Concat(new[]
        {
            (XSharpDialect.VO, "FUNCTION NoParens AS INT\r\nRETURN 1\r\nPROCEDURE P1(a, b) CLIPPER\r\nRETURN\r\n" +
                "FUNCTION LF() AS INT\r\n    LOCAL FUNCTION Inner(a AS INT) AS INT\r\n        RETURN a + 1\r\n    END FUNCTION\r\n" +
                "    LOCAL PROCEDURE NoArgs\r\n        QOut()\r\n    END PROCEDURE\r\n    NoArgs()\r\n    RETURN Inner(1)\r\n" +
                "_DLL FUNCTION Tick() AS DWORD PASCAL:KERNEL32.GetTickCount\r\n_DLL FUNCTION Tock AS DWORD PASCAL:KERNEL32.GetTickCount\r\n" +
                "DELEGATE DG(x AS INT) AS INT\r\nDELEGATE DG2 AS VOID\r\nMETHOD Ext(a AS INT) AS VOID CLASS C2\r\nRETURN\r\n" +
                "ACCESS Acc CLASS C2\r\nRETURN 1\r\nCLASS C2\r\n    CONSTRUCTOR\r\n    RETURN\r\nEND CLASS\r\n"),
            (XSharpDialect.VO, "CLASS E1\r\n    PRIVATE _h AS System.EventHandler\r\n    EVENT Ev AS System.EventHandler\r\n" +
                "    EVENT Lined AS System.EventHandler ADD _h += VALUE REMOVE _h -= VALUE\r\n    EVENT Ev2 AS System.EventHandler\r\n" +
                "        ADD\r\n            QOut(VALUE)\r\n        END\r\n        REMOVE\r\n            QOut(VALUE)\r\n        END\r\n    END EVENT\r\n" +
                "    PROPERTY Q AS INT\r\n        GET\r\n            RETURN 1\r\n        END GET\r\n        SET\r\n            QOut(VALUE)\r\n        END SET\r\n    END PROPERTY\r\n" +
                "    PROPERTY Self[i AS INT] AS INT GET i\r\n    PROPERTY Auto AS INT AUTO\r\n" +
                "    DELEGATE ND(a AS INT) AS VOID\r\n    CLASS Nested\r\n        METHOD NM() AS VOID\r\n        RETURN\r\n    END CLASS\r\n" +
                "    ENUM En\r\n        One\r\n    END ENUM\r\n    METHOD NoParens AS VOID\r\n    RETURN\r\n" +
                "    STATIC OPERATOR -(a AS E1) AS E1\r\n    RETURN a\r\nEND CLASS\r\n"),
            // FoxPro statements before the first entity: the transformation makes them the body of a function of its own
            (XSharpDialect.FoxPro, "LOCAL i1\r\nFOR i1 := 1 TO 3\r\n    QOut(i1)\r\nNEXT\r\n" +
                "FUNCTION AfterMain(a)\r\n    RETURN a\r\nENDFUNC\r\n"),
            (XSharpDialect.FoxPro, "DEFINE CLASS FC AS System.Object\r\n    nVal = 1\r\n    PROCEDURE Init(a)\r\n        THIS.nVal = a\r\n    ENDPROC\r\n" +
                "    FUNCTION Get\r\n        RETURN THIS.nVal\r\n    ENDFUNC\r\nENDDEFINE\r\n" +
                "DECLARE INTEGER GetTickCount IN kernel32\r\nFUNCTION FF(x)\r\n    RETURN x\r\nENDFUNC\r\n"),
            (XSharpDialect.XPP, "CLASS XD\r\nEXPORTED:\r\n    VAR v\r\n    METHOD Plain\r\n    METHOD WithArgs(a)\r\n" +
                "    INLINE METHOD NoParens\r\n        RETURN 1\r\n    ACCESS ASSIGN METHOD Prop VAR v\r\nENDCLASS\r\n" +
                "METHOD XD:Plain\r\nRETURN SELF\r\nMETHOD XD:WithArgs(a)\r\nRETURN a\r\nFUNCTION XF(b)\r\nRETURN b\r\n"),
        }).ToArray();

        /// <summary>Does the context answer of <paramref name="fact"/> throw (a member without a parameter list for <c>DeclaredParameterCount</c>)?</summary>
        private static bool ContextThrows(XsNode xsnode, string fact)
        {
            try
            {
                XsNode.FactTable.Single(f => f.Name == fact).Context(xsnode.Context);
                return false;
            }
            catch (System.NullReferenceException)
            {
                return true;
            }
        }

        [Fact]
        public void EntityMemberData_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.EntityMemberData), MemberSources);

        [Fact]
        public void DeclaredMemberData_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.DeclaredMemberData), MemberSources);

        [Fact]
        public void HasClipperCallingConvention_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.HasClipperCallingConvention), MemberSources);

        [Fact]
        public void OwnMemberData_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.OwnMemberData), MemberSources);

        [Fact]
        public void DeclaredParameterCount_TreeEqualsContext()
            // a member without a parameter list (a property, an event, FUNCTION F without parentheses, ...): the context answer
            // throws, the fact stays with the context
            => AssertTreeEqualsContext(nameof(IXNodeFacts.DeclaredParameterCount), x => ContextThrows(x, nameof(IXNodeFacts.DeclaredParameterCount)), MemberSources);

        /// <summary>
        /// Is the member that encloses the context (from <paramref name="from"/> up) one the transformation makes, without a node in
        /// the new tree (the function around FoxPro's leading statements)?
        /// </summary>
        private static bool InMemberOfTheTransformation(IParseTree? from)
        {
            for (var p = from; p != null; p = p.Parent)
            {
                if (p is XP.IMemberContext)
                {
                    return ((XSharpParserRuleContext)p).XsNode == null;
                }
            }
            return false;
        }

        [Fact]
        public void EnclosingMemberData_TreeEqualsContext()
            // below the function the transformation makes for FoxPro's leading statements: the fact stays with the context
            => AssertTreeEqualsContext(nameof(IXNodeFacts.EnclosingMemberData), x => InMemberOfTheTransformation(x.Context.Parent), MemberSources);

        [Fact]
        public void IsFoxDefineClass_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.IsFoxDefineClass), MemberSources);

        [Fact]
        public void IsFoxClassField_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.IsFoxClassField), MemberSources);

        [Fact]
        public void FoxInheritableProperties_TreeEqualsContext()
            // the transformation fills the set in: the fact stays with the context for a DEFINE CLASS
            => AssertTreeEqualsContext(nameof(IXNodeFacts.FoxInheritableProperties),
                x => x.Context is XP.FoxclassContext || x.Context.GetChild(0) is XP.FoxclassContext, MemberSources);

        [Fact]
        public void MemberData_SameInstanceAsContext()
        {
            // the transformation fills the member data in: the tree answers the context's own instance
            int members = 0;
            var tree = XsNode.FactTable.Single(f => f.Name == nameof(IXNodeFacts.OwnMemberData)).Tree;
            foreach (var (dialect, source) in MemberSources)
            {
                var root = Compile(source, dialect, "xs").GetRoot();
                var xnode = ((LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode)root.Green).XNode;
                foreach (var xsnode in XsFactsCheck.SideObjects((xnode as XsNode)?.Context ?? xnode as IParseTree))
                {
                    if (xsnode.Context is XP.IMemberContext member)
                    {
                        members++;
                        Assert.True(xsnode.TryTreeAnswer(nameof(IXNodeFacts.OwnMemberData), tree, out var own));
                        Assert.Same(member.Data, own);
                    }
                }
            }
            Assert.True(members > 40, "member declarations: " + members);
        }

        [Fact]
        public void XsFacts_ReportsAnEqualCopyOfTheMemberData()
        {
            // member data is compared by identity: a copy is a different object the transformation does not fill in
            var method = Contexts(Bridge(Source)).OfType<XP.MethodContext>().Single();
            try
            {
                XsNode.TestOverride = (fact, node) => fact == nameof(IXNodeFacts.OwnMemberData) ? new MemberData() : null;
                Assert.StartsWith("OwnMemberData at line 2: context ", XsFactsCheck.Compare(method.XsNode!));
            }
            finally
            {
                XsNode.TestOverride = null;
            }
            Assert.Null(XsFactsCheck.Compare(method.XsNode!));
        }

        [Fact]
        public void MarkEnclosingMemberHasUndeclared_TreeEqualsContext()
        {
            // the action marks the member the tree chooses: the node itself when it declares a member, else the enclosing member; the
            // same member data as the context's walk (from the node itself up its parents)
            int marked = 0;
            foreach (var (dialect, source) in MemberSources)
            {
                var root = Compile(source, dialect, "xs").GetRoot();
                var xnode = ((LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode)root.Green).XNode;
                foreach (var xsnode in XsFactsCheck.SideObjects((xnode as XsNode)?.Context ?? xnode as IParseTree))
                {
                    XSharpParserRuleContext? walk = xsnode.Context;
                    while (walk != null && walk is not XP.IMemberContext)
                    {
                        walk = walk.Parent as XSharpParserRuleContext;
                    }
                    var expected = (walk as XP.IMemberContext)?.Data;
                    var what = xsnode.Context.GetType().Name + "/" + xsnode.Role + " at line " + xsnode.Context.Start.Line;
                    // below the function the transformation makes for FoxPro's leading statements the context marks the member
                    bool staysWithContext = InMemberOfTheTransformation(xsnode.Context);
                    Assert.True(staysWithContext != xsnode.TryMarkTarget(out var target), (staysWithContext ? "answered" : "not answered") + " from the tree: " + what);
                    Assert.True(staysWithContext || ReferenceEquals(expected, target), "other member: " + what);
                    if (expected != null)
                    {
                        marked++;
                        expected.HasUndeclared = false;
                        ((IXNodeFacts)xsnode).MarkEnclosingMemberHasUndeclared();
                        Assert.True(expected.HasUndeclared, "not marked: " + what);
                        expected.HasUndeclared = false;
                    }
                }
            }
            Assert.True(marked > 100, "marked: " + marked);
        }

        // ---------------------------------------------------------------- the facts from the new tree: member access, calls, arguments

        /// <summary>
        /// Sources for the member access, call and argument facts: member access with every operator (also implicit, in a WITH block,
        /// as a callee, as an array element, as a type, as a qualified generic name, late bound), calls of every kind with and without
        /// REF, OUT and @ arguments, omitted arguments, element access, constructor calls and chains, DO WITH, ? and ??, assignments
        /// (also of a plain FOR), codeblocks, lambdas and anonymous methods (also as array elements), FoxPro M., THIS. and alias.field
        /// with and without the fox3 pragma, XBase++ ::; with the member sources.
        /// </summary>
        private static readonly (XSharpDialect Dialect, string Source)[] CallSources = MemberSources.Concat(new[]
        {
            (XSharpDialect.VO, "FUNCTION Calls(a REF INT, o AS OBJECT) AS VOID\r\n    LOCAL s := System.String.Empty AS STRING\r\n" +
                "    LOCAL arr := {1, {|x| x + 1}, {|y AS INT| y}, {x => x}, {|| 2}, s:Length, o:ToString(), System.Text.Encoding.UTF8, DELEGATE() { 1 }} AS ARRAY\r\n" +
                "    LOCAL n := 0 AS INT\r\n    Calls(REF n, o)\r\n    Calls(@n, o)\r\n    QOut(1, , 3)\r\n    QOut(, )\r\n    s := o:ToString():Trim()\r\n" +
                "    n := s?:Length\r\n    s := o?:ToString()\r\n    o := System.Text.StringBuilder{}\r\n    o := System.Text.StringBuilder{s}\r\n" +
                "    o := System.Text.StringBuilder{REF s}\r\n    ? s + \"x\", n * 2\r\n    ?? s:Length\r\n    ?\r\n    FOR n := 1 TO 3\r\n        arr[n] := n\r\n    NEXT\r\n" +
                "    FOR n := n + 1 TO 3\r\n        arr[n, 1] := n\r\n    NEXT\r\n    FOR VAR i := 1 TO 3\r\n        n += i\r\n    NEXT\r\n" +
                "    VAR t := TYPEOF(System.String)\r\n    VAR z := SIZEOF(INT)\r\n    VAR q := System.Collections.Generic.List<INT>.Equals(o, o)\r\n" +
                "    LOCAL g := GLOBAL::System.String.Empty AS STRING\r\n    System.Int32.TryParse(\"1\", OUT VAR r)\r\n    System.Int32.TryParse(\"1\", OUT r2 AS INT)\r\n" +
                "    System.Int32.TryParse(\"1\", OUT NULL)\r\n    n := o:&Name\r\n    n := (o:ToString()):Length\r\n    n := SELF:n + SUPER:n\r\n    RETURN\r\n" +
                "CLASS CC INHERIT System.Object\r\n    PROTECT p AS INT\r\n    CONSTRUCTOR(a AS INT, b REF INT)\r\n        SUPER(a, REF b)\r\n        SELF:p := a\r\n" +
                "        p := SELF:p + a\r\n        LOCAL h := System.EventHandler{SELF, @H()} AS System.EventHandler\r\n    RETURN\r\n" +
                "    METHOD H(s AS OBJECT, e AS System.EventArgs) AS VOID\r\n        WITH s\r\n            :ToString()\r\n            .GetHashCode()\r\n        END WITH\r\n" +
                "    RETURN\r\nEND CLASS\r\n"),
            (XSharpDialect.FoxPro, "FUNCTION FoxAcc(o)\r\n    LOCAL lcVal\r\n    lcVal = M.lcVal\r\n    lcVal = m.lcVal + o.Name\r\n    lcVal = customer.name\r\n" +
                "    o.Method()\r\n    o.Name.Trim()\r\n    DO FoxAcc WITH lcVal, 1\r\n    DO FoxAcc\r\n    FOR lcVal := 1 TO 3\r\n        ? lcVal\r\n    ENDFOR\r\n" +
                "    RETURN lcVal\r\nENDFUNC\r\n" +
                "#pragma options(\"fox3\", on)\r\nFUNCTION FoxCur(o)\r\n    RETURN o.Name + customer.name + M.o\r\nENDFUNC\r\n"),
            (XSharpDialect.XPP, "CLASS XA\r\nEXPORTED:\r\n    VAR v\r\n    METHOD Get\r\nENDCLASS\r\nMETHOD XA:Get\r\n    ::v := ::v + self:v\r\n    ::Get()\r\nRETURN ::v\r\n"),
        }).ToArray();

        /// <summary>Is the context an access member (the context answer of the facts that read the parts of one throws for any other context)?</summary>
        private static bool NotAnAccessMember(XsNode xsnode) => xsnode.Context is not XP.AccessMemberContext;

        /// <summary>
        /// Is the context a call written with a REF, OUT or @ argument, or a DO WITH with arguments? The transformation decides whether
        /// it passes the arguments by reference (an intrinsic it generates otherwise, the /vo7 pragma for @, a DO WITH name): the fact
        /// stays with the context.
        /// </summary>
        private static bool CallDecidedByTheTransformation(XsNode xsnode, bool methodCallOnly)
        {
            var context = xsnode.Context;
            if (context is XP.DoStmtContext doStmt)
            {
                return !methodCallOnly && doStmt.ArgList != null && doStmt.ArgList._Args.Count > 0 && !doStmt.ArgList.IsMissing;
            }
            if (context is XP.ArrayAccessContext access)
            {
                return access.ArgList != null && access.ArgList._Args.Any(a => a.Expr is XP.PrefixExpressionContext pe && pe.Op.Type == XSharpLexer.ADDROF);
            }
            if (context is not XP.ICallContext call || (methodCallOnly && context is not XP.MethodCallContext) || call.Arguments == null)
            {
                return false;
            }
            return call.Arguments._Args.Any(a => a.RefOut != null || (a.Expr is XP.PrefixExpressionContext pe && pe.Op.Type == XSharpLexer.ADDROF));
        }

        /// <summary>Is the enclosing context an access member without a side object (a qualified generic name used as an expression)?</summary>
        private static bool BelowAccessMemberWithoutSideObject(XsNode xsnode)
            => xsnode.Context is not XP.AccessMemberContext && xsnode.Context.Parent is XP.AccessMemberContext { XsNode: null };

        [Fact]
        public void IsMemberAccess_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.IsMemberAccess), CallSources);

        [Fact]
        public void MemberAccessOperator_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.MemberAccessOperator), CallSources);

        [Fact]
        public void MemberAccessNameText_TreeEqualsContext()
            => AssertTreeEqualsContext(nameof(IXNodeFacts.MemberAccessNameText), NotAnAccessMember, CallSources);

        [Fact]
        public void MemberAccessOperatorThroughArrayElement_TreeEqualsContext()
            => AssertTreeEqualsContext(nameof(IXNodeFacts.MemberAccessOperatorThroughArrayElement), CallSources);

        [Fact]
        public void TypeOrNamespaceText_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.TypeOrNamespaceText), CallSources);

        [Fact]
        public void InvokedExpression_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.InvokedExpression), CallSources);

        [Fact]
        public void InvokedExpressionText_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.InvokedExpressionText), CallSources);

        [Fact]
        public void AssignmentLeft_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.AssignmentLeft), CallSources);

        [Fact]
        public void AssignmentRight_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.AssignmentRight), CallSources);

        [Fact]
        public void IsCall_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.IsCall), CallSources);

        /// <summary>The ranks of a type written as an element access are no call.</summary>
        [Fact]
        public void IsCall_RanksOfAType_TreeEqualsContext()
            => AssertTreeEqualsContext(nameof(IXNodeFacts.IsCall), new[]
            {
                (XSharpDialect.VO, "FUNCTION Ranks(a AS INT[]) AS VOID\r\n    VAR t := TYPEOF(BYTE[])\r\n    t := TYPEOF(INT[,])\r\n    ? a[1]\r\n    RETURN\r\n"),
            });

        [Fact]
        public void CallHasRefArguments_TreeEqualsContext()
            => AssertTreeEqualsContext(nameof(IXNodeFacts.CallHasRefArguments), x => CallDecidedByTheTransformation(x, methodCallOnly: false), CallSources);

        [Fact]
        public void MethodCallHasRefArguments_TreeEqualsContext()
            => AssertTreeEqualsContext(nameof(IXNodeFacts.MethodCallHasRefArguments), x => CallDecidedByTheTransformation(x, methodCallOnly: true), CallSources);

        [Fact]
        public void PrimaryCtorCallHasRefArguments_TreeEqualsContext()
            => AssertTreeEqualsContext(nameof(IXNodeFacts.PrimaryCtorCallHasRefArguments), CallSources);

        [Fact]
        public void IsNamedArgument_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.IsNamedArgument), CallSources);

        [Fact]
        public void ArgumentRefOutToken_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.ArgumentRefOutToken), CallSources);

        [Fact]
        public void IsFoxMemberAccess_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.IsFoxMemberAccess), CallSources);

        [Fact]
        public void IsDotExpression_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.IsDotExpression), CallSources);

        [Fact]
        public void HasMPrefix_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.HasMPrefix), CallSources);

        [Fact]
        public void FoxAreaName_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.FoxAreaName), NotAnAccessMember, CallSources);

        [Fact]
        public void FoxFieldName_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.FoxFieldName), NotAnAccessMember, CallSources);

        [Fact]
        public void HasThisReference_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.HasThisReference), NotAnAccessMember, CallSources);

        [Fact]
        public void FoxReceiverIsSimpleName_TreeEqualsContext()
            => AssertTreeEqualsContext(nameof(IXNodeFacts.FoxReceiverIsSimpleName), NotAnAccessMember, CallSources);

        [Fact]
        public void SelfOrParentMemberAccess_TreeEqualsContext()
            => AssertTreeEqualsContext(nameof(IXNodeFacts.SelfOrParentMemberAccess), BelowAccessMemberWithoutSideObject, CallSources);

        [Fact]
        public void IsDirectArgument_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.IsDirectArgument), CallSources);

        [Fact]
        public void IsDirectArgumentOrAssignmentOperand_TreeEqualsContext()
            => AssertTreeEqualsContext(nameof(IXNodeFacts.IsDirectArgumentOrAssignmentOperand), CallSources);

        [Fact]
        public void ParentIsQoutStatement_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.ParentIsQoutStatement), CallSources);

        [Fact]
        public void IsMissingArgument_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.IsMissingArgument), CallSources);

        [Fact]
        public void IsRealCodeBlock_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.IsRealCodeBlock), CallSources);

        [Fact]
        public void CodeBlockSource_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.CodeBlockSource), CallSources);

        [Fact]
        public void CallFacts_SourcesReachEveryAnswer()
        {
            // the sources give every fact of the group an answer other than false/null somewhere (the tests above compare them)
            var seen = new HashSet<string>();
            int unansweredCalls = 0, sideObjects = 0;
            foreach (var (dialect, source) in CallSources)
            {
                var root = Compile(source, dialect, "xs").GetRoot();
                var xnode = ((LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode)root.Green).XNode;
                foreach (var xsnode in XsFactsCheck.SideObjects((xnode as XsNode)?.Context ?? xnode as IParseTree))
                {
                    sideObjects++;
                    foreach (var (name, context, tree) in XsNode.FactTable)
                    {
                        object? answer;
                        try
                        {
                            answer = context(xsnode.Context);
                        }
                        catch (System.Exception)
                        {
                            continue;
                        }
                        if (answer != null && !(answer is bool b && !b) && !(answer is string s && s.Length == 0))
                        {
                            seen.Add(name);
                        }
                    }
                    if (CallDecidedByTheTransformation(xsnode, methodCallOnly: false))
                    {
                        unansweredCalls++;
                    }
                }
            }
            var group = new[]
            {
                nameof(IXNodeFacts.IsMemberAccess), nameof(IXNodeFacts.MemberAccessOperator), nameof(IXNodeFacts.MemberAccessOperatorThroughArrayElement),
                nameof(IXNodeFacts.TypeOrNamespaceText), nameof(IXNodeFacts.InvokedExpression), nameof(IXNodeFacts.InvokedExpressionText),
                nameof(IXNodeFacts.AssignmentLeft), nameof(IXNodeFacts.AssignmentRight), nameof(IXNodeFacts.IsCall), nameof(IXNodeFacts.CallHasRefArguments),
                nameof(IXNodeFacts.MethodCallHasRefArguments), nameof(IXNodeFacts.IsNamedArgument), nameof(IXNodeFacts.ArgumentRefOutToken),
                nameof(IXNodeFacts.IsFoxMemberAccess), nameof(IXNodeFacts.IsDotExpression), nameof(IXNodeFacts.HasMPrefix), nameof(IXNodeFacts.FoxAreaName),
                nameof(IXNodeFacts.FoxFieldName), nameof(IXNodeFacts.HasThisReference), nameof(IXNodeFacts.FoxReceiverIsSimpleName),
                nameof(IXNodeFacts.SelfOrParentMemberAccess), nameof(IXNodeFacts.IsDirectArgument), nameof(IXNodeFacts.IsDirectArgumentOrAssignmentOperand),
                nameof(IXNodeFacts.ParentIsQoutStatement), nameof(IXNodeFacts.IsMissingArgument), nameof(IXNodeFacts.IsRealCodeBlock),
                nameof(IXNodeFacts.CodeBlockSource),
            };
            Assert.Empty(group.Except(seen));
            Assert.True(unansweredCalls > 0 && unansweredCalls * 50 < sideObjects, "calls decided by the transformation: " + unansweredCalls + " of " + sideObjects);
        }

        [Fact]
        public void CallFacts_ComputedWhenBridged()
        {
            // the facts are read while method bodies are bound and emitted in parallel: the parts they read are found at the parse
            foreach (var (dialect, source) in CallSources)
            {
                var root = Compile(source, dialect, "xs").GetRoot();
                var xnode = ((LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode)root.Green).XNode;
                foreach (var xsnode in XsFactsCheck.SideObjects((xnode as XsNode)?.Context ?? xnode as IParseTree))
                {
                    Assert.True(xsnode.ShapeKnown, "shape found after the parse: " + xsnode.Context.GetType().Name + "/" + xsnode.Role);
                }
            }
        }

        // ---------------------------------------------------------------- the facts from the new tree: casts, literals and operators, declarations

        /// <summary>
        /// Sources for the cast, literal, operator and declaration facts: VO casts and conversions (also <c>__CASTCLASS</c>, DATE(_CAST, x),
        /// nested, as an operand, in an argument, a DEFINE, a LOCAL, a GLOBAL, an IF condition), type casts, NIL and NULL_PTR alone and as the
        /// start of a larger expression, binary expressions and assignments as codeblock bodies and array elements, assignment operators,
        /// DEFINEs with and without a type, VOSTRUCT and UNION members with named and native typed pointers, METHOD, ACCESS and ASSIGN, FoxPro
        /// DIMENSION, DECLARE and LOCAL ARRAY; with the call sources.
        /// </summary>
        private static readonly (XSharpDialect Dialect, string Source)[] OperatorSources = CallSources.Concat(new[]
        {
            (XSharpDialect.VO, "VOSTRUCT SP\r\n    MEMBER p AS SP PTR\r\n    MEMBER q AS BYTE PTR\r\n    MEMBER r IS SP\r\n    MEMBER s AS INT\r\n" +
                "    MEMBER DIM d[2] AS SP PTR\r\n    MEMBER t\r\nUNION UP\r\n    MEMBER a AS INT\r\n    MEMBER b AS SP PTR\r\n" +
                "DEFINE D1 := INT(_CAST, 1)\r\nDEFINE D2 := 2 AS INT\r\nDEFINE D3 := NIL\r\nGLOBAL gp := NULL_PTR AS SP PTR\r\n" +
                "FUNCTION Ops(o AS OBJECT, p AS PTR) AS VOID\r\n    LOCAL n := INT(_CAST, o) AS INT\r\n    LOCAL w := WORD(n) AS WORD\r\n" +
                "    LOCAL u AS USUAL\r\n    LOCAL lp AS SP PTR\r\n    n := (INT) w + DWORD(_CAST, n) - INT(w)\r\n    u := NIL\r\n    u := NIL == u\r\n" +
                "    Ops(NIL, NULL_PTR)\r\n    Ops(NIL == u, NULL_PTR)\r\n    p := NULL_PTR\r\n    u := {NIL, n + 1, NULL_PTR, {|| NIL}, n := 2, NIL + 1}\r\n" +
                "    u := {|a| a + 1}\r\n    u := {|a| a:ToString(), a + 1}\r\n    u := {|| NIL == u}\r\n    u := {|a| a := 1}\r\n" +
                "    o := __CASTCLASS(OBJECT, o)\r\n    n += INT(_CAST, PTR(_CAST, p))\r\n    n -= INT(_CAST, (INT) w)\r\n" +
                "    IF INT(n) > 1 .AND. n != 2\r\n        QOut(INT(_CAST, n) + 1, (WORD) n)\r\n    ENDIF\r\n    u := DATE(_CAST, n)\r\n" +
                "    u := PTR(BYTE, p)\r\n    QOut(INT(_CAST, n := 1))\r\n    WORD(n)\r\n    RETURN\r\n" +
                "CLASS CM\r\n    EXPORT e := INT(_CAST, 1) AS INT\r\n    METHOD M1(a := 1 AS INT) AS VOID\r\n    RETURN\r\n    ACCESS A1 AS INT\r\n" +
                "    RETURN INT(_CAST, 1)\r\n    ASSIGN A1(v AS INT)\r\n    RETURN\r\nEND CLASS\r\n" +
                "CLASS CN INHERIT CM\r\n    CONSTRUCTOR(o)\r\n        SUPER(NIL)\r\n    RETURN\r\n    CONSTRUCTOR(o, p)\r\n        SUPER(NULL_PTR, NIL)\r\n    RETURN\r\nEND CLASS\r\n"),
            (XSharpDialect.FoxPro, "FUNCTION FoxDim()\r\n    DIMENSION arr(3)\r\n    DECLARE arr2(2, 2)\r\n    LOCAL ARRAY la(2)\r\n    arr(1) = NIL\r\n" +
                "    RETURN arr\r\nENDFUNC\r\n"),
        }).ToArray();

        /// <summary>Is the context no DEFINE (the context answer of the DEFINE facts casts to one and throws for any other context)?</summary>
        private static bool NotADefine(XsNode xsnode) => xsnode.Context is not XP.VodefineContext;

        [Fact]
        public void CastForm_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.CastForm), OperatorSources);

        [Fact]
        public void IsCastClass_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.IsCastClass), OperatorSources);

        [Fact]
        public void EnclosingCastForm_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.EnclosingCastForm), OperatorSources);

        [Fact]
        public void ContainsCast_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.ContainsCast), OperatorSources);

        /// <summary>
        /// Is the context the argument list of a constructor chain (<c>SUPER(...)</c>, registered without a role of its own) that starts
        /// with <paramref name="type"/>? Whether it has one child (one argument) stays with the context.
        /// </summary>
        private static bool ChainArgumentsStartingWith(XsNode xsnode, int type)
            => xsnode.Context is XP.ArgumentListContext && xsnode.Role == XsRole.Node && xsnode.Context.Start.Type == type;

        [Fact]
        public void IsNullPtrLiteral_TreeEqualsContext()
            => AssertTreeEqualsContext(nameof(IXNodeFacts.IsNullPtrLiteral), x => ChainArgumentsStartingWith(x, XSharpLexer.NULL_PTR), OperatorSources);

        [Fact]
        public void IsNilLiteral_TreeEqualsContext()
            => AssertTreeEqualsContext(nameof(IXNodeFacts.IsNilLiteral), x => ChainArgumentsStartingWith(x, XSharpLexer.NIL), OperatorSources);

        [Fact]
        public void LiteralToken_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.LiteralToken), OperatorSources);

        [Fact]
        public void PrimaryFirstToken_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.PrimaryFirstToken), OperatorSources);

        [Fact]
        public void IsAliasedPrimary_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.IsAliasedPrimary), OperatorSources);

        [Fact]
        public void BinaryOperator_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.BinaryOperator), OperatorSources);

        [Fact]
        public void BinaryExpressionInCodeblock_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.BinaryExpressionInCodeblock), OperatorSources);

        [Fact]
        public void BinaryExpressionThroughWrappers_TreeEqualsContext()
            => AssertTreeEqualsContext(nameof(IXNodeFacts.BinaryExpressionThroughWrappers), OperatorSources);

        [Fact]
        public void AssignmentOperator_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.AssignmentOperator), OperatorSources);

        [Fact]
        public void IsDefineInitializer_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.IsDefineInitializer), OperatorSources);

        [Fact]
        public void IsLocalVariableDeclaration_TreeEqualsContext()
            => AssertTreeEqualsContext(nameof(IXNodeFacts.IsLocalVariableDeclaration), OperatorSources);

        [Fact]
        public void IsClassVarDeclaration_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.IsClassVarDeclaration), OperatorSources);

        [Fact]
        public void IsStructMemberDeclaration_TreeEqualsContext()
            => AssertTreeEqualsContext(nameof(IXNodeFacts.IsStructMemberDeclaration), OperatorSources);

        [Fact]
        public void DeclarationAsToken_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.DeclarationAsToken), OperatorSources);

        [Fact]
        public void TypedPointerTypeName_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.TypedPointerTypeName), OperatorSources);

        [Fact]
        public void IsNamedTypedPointer_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.IsNamedTypedPointer), OperatorSources);

        [Fact]
        public void DefineName_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.DefineName), NotADefine, OperatorSources);

        [Fact]
        public void DefineHasType_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.DefineHasType), NotADefine, OperatorSources);

        [Fact]
        public void IsFoxDimensionVariable_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.IsFoxDimensionVariable), OperatorSources);

        [Fact]
        public void IsMethodDeclaration_TreeEqualsContext() => AssertTreeEqualsContext(nameof(IXNodeFacts.IsMethodDeclaration), OperatorSources);

        [Fact]
        public void OperatorFacts_SourcesReachEveryAnswer()
        {
            // the sources give every fact of the group an answer other than false/null/None somewhere (the tests above compare them)
            var seen = new HashSet<string>();
            foreach (var (dialect, source) in OperatorSources)
            {
                var root = Compile(source, dialect, "xs").GetRoot();
                var xnode = ((LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode)root.Green).XNode;
                foreach (var xsnode in XsFactsCheck.SideObjects((xnode as XsNode)?.Context ?? xnode as IParseTree))
                {
                    foreach (var (name, context, tree) in XsNode.FactTable)
                    {
                        object? answer;
                        try
                        {
                            answer = context(xsnode.Context);
                        }
                        catch (System.Exception)
                        {
                            continue;
                        }
                        if (answer != null && !(answer is bool b && !b) && !(answer is XCastForm f && f == XCastForm.None))
                        {
                            seen.Add(name);
                        }
                    }
                }
            }
            // CastForm, PrimaryFirstToken, IsAliasedPrimary, IsLocalVariableDeclaration and IsClassVarDeclaration answer for contexts
            // without a side object only (OperatorFacts_ContextsWithoutSideObject)
            var group = new[]
            {
                nameof(IXNodeFacts.IsCastClass), nameof(IXNodeFacts.EnclosingCastForm), nameof(IXNodeFacts.ContainsCast),
                nameof(IXNodeFacts.IsNullPtrLiteral), nameof(IXNodeFacts.IsNilLiteral), nameof(IXNodeFacts.LiteralToken),
                nameof(IXNodeFacts.BinaryOperator), nameof(IXNodeFacts.BinaryExpressionInCodeblock), nameof(IXNodeFacts.BinaryExpressionThroughWrappers),
                nameof(IXNodeFacts.AssignmentOperator), nameof(IXNodeFacts.IsDefineInitializer), nameof(IXNodeFacts.IsStructMemberDeclaration),
                nameof(IXNodeFacts.DeclarationAsToken), nameof(IXNodeFacts.TypedPointerTypeName), nameof(IXNodeFacts.IsNamedTypedPointer),
                nameof(IXNodeFacts.DefineName), nameof(IXNodeFacts.DefineHasType), nameof(IXNodeFacts.IsFoxDimensionVariable),
                nameof(IXNodeFacts.IsMethodDeclaration),
            };
            Assert.Empty(group.Except(seen));
        }

        [Fact]
        public void OperatorFacts_ContextsWithoutSideObject()
        {
            // the tree answers CastForm, PrimaryFirstToken and IsAliasedPrimary (a primaryExpression), IsLocalVariableDeclaration (a
            // localvar) and IsClassVarDeclaration (a classvar) with a constant: the bridge builds these rules without an origin
            int seen = 0;
            foreach (var (dialect, source) in OperatorSources)
            {
                var root = (LanguageService.CodeAnalysis.XSharp.Syntax.CompilationUnitSyntax)Compile(source, dialect, "xs").GetRoot();
                var xnode = ((LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode)root.Green).XNode;
                foreach (var ctx in Contexts((xnode as XsNode)?.Context ?? (IParseTree)xnode!))
                {
                    if (ctx is XP.PrimaryExpressionContext or XP.LocalvarContext or XP.ClassvarContext)
                    {
                        seen++;
                        Assert.True(ctx.XsNode == null, ctx.GetType().Name + " has a side object at line " + ctx.Start.Line);
                    }
                }
            }
            Assert.True(seen > 100, "contexts seen: " + seen);
        }

        [Fact]
        public void OperatorFacts_EnclosingIsTheNearestSideObject()
        {
            // the enclosing side object (the walk of EnclosingCastForm): the parent's when the parent has one, else the nearest above
            foreach (var (dialect, source) in OperatorSources)
            {
                var root = Compile(source, dialect, "xs").GetRoot();
                var xnode = ((LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode)root.Green).XNode;
                foreach (var xsnode in XsFactsCheck.SideObjects((xnode as XsNode)?.Context ?? xnode as IParseTree))
                {
                    var above = xsnode.Context.Parent as XSharpParserRuleContext;
                    while (above != null && above.XsNode == null)
                    {
                        above = above.Parent as XSharpParserRuleContext;
                    }
                    Assert.Same(above?.XsNode, xsnode.Enclosing);
                    Assert.True(xsnode.Parent == null || xsnode.Parent == xsnode.Enclosing, "parent and enclosing differ: " + xsnode.Context.GetType().Name);
                }
            }
        }

        private const string DocSource = "/// <summary>The function.</summary>\r\nFUNCTION F(a AS INT) AS INT\r\n// a comment\r\nLOCAL x := a AS INT\r\nRETURN x\r\n" +
            "/// <summary>The class.</summary>\r\nCLASS C\r\n    /// <summary>The method.</summary>\r\n    METHOD M() AS VOID\r\n    RETURN\r\nEND CLASS\r\n";

        /// <summary>The leading trivia and the function documentation of every node of <paramref name="tree"/> whose XNode is a side object: (from the side object, from its context).</summary>
        private static List<(string Tree, string Context)> TriviaOfXsNodes(LanguageService.CodeAnalysis.SyntaxTree tree, bool functionDoc)
        {
            var cu = (LanguageService.CodeAnalysis.XSharp.Syntax.CompilationUnitSyntax)tree.GetRoot();
            var result = new List<(string, string)>();
            foreach (var node in cu.DescendantNodesAndSelf().OfType<LanguageService.CodeAnalysis.XSharp.XSharpSyntaxNode>())
            {
                if (((LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode)node.Green).XNode is XsNode xsnode)
                {
                    IXNodeFacts side = xsnode, context = xsnode.Context;
                    result.Add(functionDoc
                        ? (side.GetFunctionDoc(node, cu).ToFullString(), context.GetFunctionDoc(node, cu).ToFullString())
                        : (side.GetLeadingTrivia(node, cu).ToFullString(), context.GetLeadingTrivia(node, cu).ToFullString()));
                }
            }
            return result;
        }

        [Fact]
        public void PositionSpans_ComputedWhenBridged()
        {
            // the facts are read while method bodies are bound and emitted in parallel: nothing is left to compute after the parse
            foreach (var (dialect, source) in PositionSources)
            {
                var root = Compile(source, dialect, "xs").GetRoot();
                var xnode = ((LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode)root.Green).XNode;
                foreach (var xsnode in XsFactsCheck.SideObjects((xnode as XsNode)?.Context ?? xnode as IParseTree))
                {
                    Assert.True(xsnode.SpanKnown, "span computed after the parse: " + xsnode.Context.GetType().Name + "/" + xsnode.Role);
                }
            }
        }

        [Fact]
        public void PositionFacts_SameAnswersFromManyThreads()
        {
            foreach (var (dialect, source) in PositionSources)
            {
                var root = Compile(source, dialect, "xs").GetRoot();
                var xnode = ((LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpSyntaxNode)root.Green).XNode;
                var xsnodes = XsFactsCheck.SideObjects((xnode as XsNode)?.Context ?? xnode as IParseTree).ToList();
                // every thread reads the position facts of every side object, in its own order; all answers must be the same
                static string Answers(XsNode x)
                {
                    var t = (IXParseTree)x;
                    var f = (IXNodeFacts)x;
                    return t.Position + "/" + t.FullWidth + "/" + t.Line + "/" + t.Column + "/" + f.SourceText + "/" + f.FirstToken?.StartIndex;
                }
                var results = new string[8][];
                System.Threading.Tasks.Parallel.For(0, results.Length, k =>
                {
                    var order = Enumerable.Range(0, xsnodes.Count).Select(i => (i * (k + 1) * 7919) % xsnodes.Count).Distinct().ToList();
                    var answers = new string[xsnodes.Count];
                    foreach (var i in order.Concat(Enumerable.Range(0, xsnodes.Count)))
                    {
                        answers[i] = Answers(xsnodes[i]);
                    }
                    results[k] = answers;
                });
                var expected = xsnodes.Select(x => Answers(x)).ToArray();
                Assert.All(results, r => Assert.Equal(expected, r));
            }
        }

        [Fact]
        public void GetLeadingTrivia_TreeEqualsContext()
        {
            var trivia = TriviaOfXsNodes(Compile(DocSource, XSharpDialect.VO, "xs"), functionDoc: false);
            Assert.Contains(trivia, t => t.Context.Contains("The method."));
            Assert.All(trivia, t => Assert.Equal(t.Context, t.Tree));
        }

        [Fact]
        public void GetFunctionDoc_TreeEqualsContext()
        {
            // the documentation of the members of the generated Functions class: read off the generated node
            var docs = TriviaOfXsNodes(Compile(DocSource, XSharpDialect.VO, "xs"), functionDoc: true);
            Assert.Contains(docs, t => t.Context.Contains("Compiler generated"));
            Assert.All(docs, t => Assert.Equal(t.Context, t.Tree));
        }

        [Fact]
        public void FactTable_CoversEveryParameterlessFact()
        {
            var expected = typeof(IXNodeFacts).GetProperties().Concat(typeof(IXParseTree).GetProperties())
                .Where(p => p.Name != nameof(IXParseTree.CsNode) && p.GetIndexParameters().Length == 0)
                .Select(p => p.Name).OrderBy(n => n, System.StringComparer.Ordinal);
            Assert.Equal(expected, XsFactsCheck.FactNames.OrderBy(n => n, System.StringComparer.Ordinal));
        }

        // ---------------------------------------------------------------- statements: type tests moved to the side objects

        private const string StatementsSource =
            "FUNCTION F(a AS INT) AS USUAL\r\n" +
            "LOCAL i AS INT\r\n" +
            "LOCAL o AS OBJECT\r\n" +
            "FOR i := 1 TO 3\r\n    EXIT\r\nNEXT\r\n" +
            "FOR i = 1 TO 3\r\n    LOOP\r\nNEXT\r\n" +
            "FOR VAR j := 1 TO 3\r\n    NOP\r\nNEXT\r\n" +
            "FOREACH VAR x IN <INT>{1, 2}\r\n    ? x\r\nNEXT\r\n" +
            "DO WHILE a > 0\r\n    a--\r\nENDDO\r\n" +
            "REPEAT\r\n    a++\r\nUNTIL a > 3\r\n" +
            "BEGIN SCOPE\r\n    ? a\r\nEND SCOPE\r\n" +
            "BEGIN LOCK o\r\n    RETURN 1\r\nEND LOCK\r\n" +
            "BEGIN SEQUENCE\r\n    BREAK 1\r\nRECOVER USING u\r\n    ? u\r\nEND SEQUENCE\r\n" +
            "TRY\r\n    THROW System.Exception{}\r\nCATCH e AS System.Exception\r\n    ? e\r\nFINALLY\r\n    NOP\r\nEND TRY\r\n" +
            "IF a == 1\r\n    RETURN 1\r\nELSEIF a == 2\r\n    RETURN 2\r\nELSE\r\n    THROW System.Exception{}\r\nENDIF\r\n" +
            "IF a == 3\r\n    RETURN 3\r\nENDIF\r\n" +
            "DO CASE\r\nCASE a == 1\r\n    RETURN 1\r\nOTHERWISE\r\n    RETURN 2\r\nENDCASE\r\n" +
            "DO CASE\r\nCASE a == 1\r\n    NOP\r\nENDCASE\r\n" +
            "SWITCH a\r\nCASE 1\r\n    RETURN 1\r\nCASE 2\r\n    EXIT\r\nCASE 3\r\n    FOR i := 1 TO 2\r\n        EXIT\r\n    NEXT\r\n" +
            "CASE 4\r\n    IF a == 4\r\n        EXIT\r\n    ENDIF\r\nCASE 5\r\n    DO CASE\r\n    CASE a == 5\r\n        EXIT\r\n    ENDCASE\r\n" +
            "CASE 6\r\n    BEGIN SCOPE\r\n        EXIT\r\n    END SCOPE\r\nOTHERWISE\r\n    NOP\r\nEND SWITCH\r\n" +
            "SWITCH a\r\nCASE 1\r\n    SWITCH i\r\n    CASE 1\r\n        RETURN 1\r\n    OTHERWISE\r\n        RETURN 2\r\n    END SWITCH\r\nCASE 2\r\n    NOP\r\nEND SWITCH\r\n" +
            "? a\r\n" +
            "RETURN NIL\r\n";

        private static Core.StatementShape ContextShape(XP.StatementContext s) => s switch
        {
            XP.JumpStmtContext => Core.StatementShape.Jump,
            XP.ReturnStmtContext => Core.StatementShape.Return,
            XP.ILoopStmtContext => Core.StatementShape.Loop,
            XP.IBlockStmtContext => Core.StatementShape.Block,
            XP.IfStmtContext => Core.StatementShape.If,
            XP.CaseStmtContext => Core.StatementShape.Case,
            XP.SwitchStmtContext => Core.StatementShape.Switch,
            _ => Core.StatementShape.Other
        };

        [Fact]
        public void ContainsExitStatement_ShapeOf_SameAsContextTest()
        {
            var stmts = Contexts(Bridge(StatementsSource)).OfType<XP.StatementContext>().Where(s => s.XsNode != null).ToList();
            var shapes = new HashSet<Core.StatementShape>();
            foreach (var s in stmts)
            {
                var shape = Core.ShapeOf(s.XsNode!);
                Assert.True(ContextShape(s) == shape, s.GetType().Name + " is " + shape);
                shapes.Add(shape);
                if (shape is Core.StatementShape.Loop or Core.StatementShape.Block)
                {
                    // the statement block of ANTLR's IBlockStmtContext
                    Assert.Same(((XP.IBlockStmtContext)s).Statements, s.XsOrigin!.Node(Core.BodyOf(s.XsOrigin)).Context);
                }
            }
            // every form, the 'other' statements included
            Assert.Equal(System.Enum.GetValues(typeof(Core.StatementShape)).Length, shapes.Count);
        }

        [Fact]
        public void ContainsExitStatement_NeedsBreak_SameAsContextTest()
        {
            var blocks = Contexts(Bridge(StatementsSource)).OfType<XP.StatementBlockContext>().Where(b => b.XsOrigin != null).ToList();
            var exits = new HashSet<bool>();
            var breaks = new HashSet<bool>();
            foreach (var block in blocks)
            {
                var nodes = Core.BlockStatements(block.XsOrigin!);
                Assert.Equal(block._Stmts.Select(s => s.XsNode), nodes);
                var exit = Core.ContainsExitStatement(nodes);
                Assert.Equal(ContextContainsExit(block._Stmts), exit);
                exits.Add(exit);
                foreach (var inSideLoop in new[] { false, true })
                {
                    var needs = Core.NeedsBreak(nodes, inSideLoop);
                    Assert.Equal(ContextNeedsBreak(block._Stmts, inSideLoop), needs);
                    breaks.Add(needs);
                }
            }
            Assert.Equal(2, exits.Count);
            Assert.Equal(2, breaks.Count);
        }

        /// <summary>The context-based <c>ContainsExitStatement</c> of the transformation, as the reference.</summary>
        private static bool ContextContainsExit(IList<XP.StatementContext> stmts)
        {
            foreach (var stmt in stmts)
            {
                switch (stmt)
                {
                    case XP.JumpStmtContext jmpstmt:
                        return jmpstmt.Key.Type == XP.EXIT;
                    case XP.ILoopStmtContext:
                        continue;
                    case XP.IBlockStmtContext blockstmt:
                        return ContextContainsExit(blockstmt.Statements._Stmts);
                    case XP.IfStmtContext ifstmt:
                        return ifstmt._IfBlocks.Any(b => ContextContainsExit(b.StmtBlk._Stmts));
                    case XP.CaseStmtContext docasestmt:
                        return docasestmt._CaseBlocks.Any(b => ContextContainsExit(b.StmtBlk._Stmts));
                }
            }
            return false;
        }

        /// <summary>The context-based <c>NeedsBreak</c> of the transformation, as the reference.</summary>
        private static bool ContextNeedsBreak(IList<XP.StatementContext> stmts, bool inSideLoop = false)
        {
            if (stmts.Count == 0)
                return true;
            switch (stmts.Last())
            {
                case XP.ReturnStmtContext:
                    return false;
                case XP.JumpStmtContext jmpstmt:
                    switch (jmpstmt.Key.Type)
                    {
                        case XP.THROW:
                        case XP.BREAK:
                            return false;
                        case XP.EXIT when !inSideLoop:
                        case XP.LOOP when !inSideLoop:
                            return false;
                    }
                    return true;
                case XP.IfStmtContext ifstmt:
                    if (ifstmt._IfBlocks.Any(b => ContextNeedsBreak(b.StmtBlk._Stmts)))
                        return true;
                    return ifstmt.ElseStmtBlk == null || ContextNeedsBreak(ifstmt.ElseStmtBlk._Stmts);
                case XP.CaseStmtContext docasestmt:
                    if (docasestmt._CaseBlocks.Any(b => ContextNeedsBreak(b.StmtBlk._Stmts)))
                        return true;
                    return docasestmt.OtherwiseStmtBlk == null || ContextNeedsBreak(docasestmt.OtherwiseStmtBlk._Stmts);
                case XP.IBlockStmtContext blockstmt:
                    return ContextNeedsBreak(blockstmt.Statements._Stmts);
                case XP.SwitchStmtContext swstmt:
                    bool hasdefault = false;
                    foreach (var swBlock in swstmt._SwitchBlock)
                    {
                        if (swBlock.StmtBlk._Stmts.Count > 0 && ContextNeedsBreak(swBlock.StmtBlk._Stmts))
                            return true;
                        if (swBlock.Key.Type == XP.OTHERWISE)
                            hasdefault = true;
                    }
                    return !hasdefault;
            }
            return true;
        }

        [Fact]
        public void LowerFor_ForAssignmentIsComparison_SameAsContextTest()
        {
            var fors = Contexts(Bridge(StatementsSource)).OfType<XP.ForStmtContext>().Where(f => f.AssignExpr != null).ToList();
            var seen = new HashSet<bool>();
            foreach (var f in fors)
            {
                Assert.True(f.AssignExpr is XP.AssignmentExpressionContext or XP.BinaryExpressionContext, f.AssignExpr.GetType().Name);
                var comparison = Core.ForAssignmentIsComparison(f.XsOrigin!);
                Assert.Equal(f.AssignExpr is XP.BinaryExpressionContext, comparison);
                seen.Add(comparison);
            }
            Assert.Equal(2, seen.Count);
        }

        private const string ReturnSource =
            "CLASS C\r\n" +
            "CONSTRUCTOR()\r\nRETURN SELF\r\n" +
            "METHOD M1() AS USUAL\r\nRETURN 1\r\n" +
            "METHOD M2() AS USUAL\r\nRETURN \"a\"\r\n" +
            "METHOD M3() AS USUAL\r\nRETURN (1)\r\n" +
            "METHOD M4() AS USUAL\r\nRETURN ((2), 3)\r\n" +
            "METHOD M5(x AS USUAL) AS USUAL\r\nRETURN x\r\n" +
            "METHOD M6() AS USUAL\r\nRETURN SELF:M1()\r\n" +
            "METHOD M7() AS USUAL\r\nRETURN (SELF)\r\n" +
            "METHOD M8() AS USUAL\r\nRETURN (1, SELF)\r\n" +
            "METHOD M9() AS VOID\r\nSELF:Run({ |o, e|\r\n? o, e\r\nRETURN 4\r\n})\r\nRETURN\r\n" +
            "METHOD M10() AS USUAL\r\nLOCAL cb := {|a| a + 1 } AS CODEBLOCK\r\nRETURN Eval(cb, 1)\r\n" +
            "METHOD M11() AS VOID\r\nLOCAL FUNCTION L() AS INT\r\nRETURN 5\r\nEND FUNCTION\r\nRETURN\r\n" +
            "METHOD Run(o AS USUAL) AS VOID\r\nRETURN\r\n" +
            "END CLASS\r\n";

        private static List<(XP.ReturnStmtContext Context, XsNode? Expression)> Returns()
            => Contexts(Bridge(ReturnSource)).OfType<XP.ReturnStmtContext>()
                .Select(r => (r, r.Expr == null ? null : r.XsOrigin!.NodeOpt(r.XsOrigin.Red<ReturnStatementSyntax>().Expression)))
                .ToList();

        [Fact]
        public void LowerReturn_IsSelfPrimary_SameAsContextTest()
        {
            var seen = new HashSet<bool>();
            foreach (var (ret, expr) in Returns().Where(r => r.Context.Expr != null))
            {
                var self = Core.IsSelfPrimary(expr);
                Assert.Equal(ret.Expr is XP.PrimaryExpressionContext && ret.Expr.GetChild(0) is XP.SelfExpressionContext, self);
                seen.Add(self);
            }
            Assert.Equal(2, seen.Count);
            Assert.False(Core.IsSelfPrimary(null));
        }

        [Fact]
        public void LowerReturn_ExpressionLiteralToken_SameAsContextTest()
        {
            var seen = new HashSet<bool>();
            foreach (var (ret, expr) in Returns().Where(r => r.Context.Expr != null))
            {
                var token = Core.ExpressionLiteralToken(expr);
                Assert.Same(LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.TokenExtensions.GetLiteralToken(ret.Expr), token);
                seen.Add(token != null);
            }
            Assert.Equal(2, seen.Count);
            Assert.Null(Core.ExpressionLiteralToken(null));
        }

        [Fact]
        public void LowerReturn_IsInLambdaOrCodeBlock_SameAsContextTest()
        {
            var seen = new HashSet<bool>();
            foreach (var (ret, _) in Returns())
            {
                var inside = Core.IsInLambdaOrCodeBlock(ret.XsNode!);
                Assert.Equal(ret.IsInLambdaOrCodeBlock(), inside);
                seen.Add(inside);
            }
            Assert.Equal(2, seen.Count);
        }

        // ---------------------------------------------------------------- declarations: type tests moved to the side objects

        private const string DeclarationsSource =
            "FUNCTION F(a AS INT, b AS STRING) AS VOID\r\n? a, b\r\nRETURN\r\n" +
            "CLASS Base\r\n" +
            "CONSTRUCTOR(a AS INT)\r\nRETURN\r\n" +
            "END CLASS\r\n" +
            "CLASS C INHERIT Base\r\n" +
            "CONSTRUCTOR()\r\nSUPER(1)\r\n? 1\r\nRETURN\r\n" +
            "CONSTRUCTOR(x AS INT)\r\nSELF()\r\n" +
            "CONSTRUCTOR(x AS INT, y AS STRING)\r\n? x\r\nSUPER(x)\r\nRETURN\r\n" +
            "CONSTRUCTOR(s AS STRING, t AS INT, u AS INT)\r\nSUPER:Init()\r\n" +
            "DESTRUCTOR()\r\n? 2\r\n" +
            "METHOD M(a AS INT, b AS INT) AS VOID\r\nRETURN\r\n" +
            "PROTECTED METHOD N() AS VOID\r\n" +
            "PROPERTY P AS INT GET 1 SET\r\n" +
            "PROPERTY Item[i AS INT, j AS INT] AS INT GET i + j\r\n" +
            "END CLASS\r\n" +
            "INTERFACE I\r\n" +
            "PROPERTY P AS INT GET SET\r\n" +
            "PUBLIC METHOD M(a AS INT) AS VOID\r\n" +
            "END INTERFACE\r\n" +
            "STRUCTURE S\r\n" +
            "PROPERTY P AS INT GET 1 SET\r\n" +
            "PUBLIC METHOD M() AS VOID\r\nRETURN\r\n" +
            "END STRUCTURE\r\n";

        [Fact]
        public void ConstructorParts_IsConstructorChain_SameAsContextTest()
        {
            var ctors = Contexts(Bridge(DeclarationsSource)).OfType<XP.ConstructorContext>().Where(c => c.XsOrigin != null).ToList();
            var seen = new HashSet<bool>();
            foreach (var ctor in ctors)
            {
                var o = ctor.XsOrigin!;
                var body = o.Red<ConstructorDeclarationSyntax>().Body;
                var chain = Core.IsConstructorChain(o, body);
                Assert.Equal(ctor.Chain != null, chain);
                if (chain)
                {
                    // the chain's carrier is registered by the body's first statement
                    Assert.Same(ctor.Chain, o.Node(body.Statements[0]).Context);
                }
                seen.Add(chain);
            }
            Assert.Equal(2, seen.Count);
        }

        [Fact]
        public void MemberParts_StatementCount_SameAsContextCount()
        {
            var members = Contexts(Bridge(DeclarationsSource)).Where(c => c.XsOrigin != null).ToList();
            var counts = new HashSet<int>();
            foreach (var ctx in members)
            {
                var o = ctx.XsOrigin!;
                var (body, stmts) = ctx switch
                {
                    XP.FuncprocContext f => (o.Red<FunctionDeclarationSyntax>().Body, f.StmtBlk),
                    XP.MethodContext m => (o.Red<MethodDeclarationSyntax>().Body, m.StmtBlk),
                    XP.ConstructorContext c => (o.Red<ConstructorDeclarationSyntax>().Body, c.StmtBlk),
                    XP.DestructorContext d => (o.Red<DestructorDeclarationSyntax>().Body, d.StmtBlk),
                    _ => (null, null),
                };
                if (body == null)
                {
                    continue;
                }
                var count = Core.StatementCount(o, body, ctx is XP.ConstructorContext { Chain: not null } ? 1 : 0);
                Assert.Equal(stmts?._Stmts?.Count ?? 0, count);
                counts.Add(count);
            }
            Assert.Contains(0, counts);
            Assert.Contains(2, counts);
        }

        [Fact]
        public void LowerEnterParameter_IsFirstOfParameterList_SameAsContextTest()
        {
            var parameters = Contexts(Bridge(DeclarationsSource)).OfType<XP.ParameterContext>().Where(p => p.XsOrigin != null).ToList();
            var seen = new HashSet<bool>();
            foreach (var par in parameters)
            {
                var first = Core.IsFirstOfParameterList(par.XsNode!);
                // the ANTLR test: the parent is a parameterList with an origin whose first parameter is this one
                var expected = par.Parent is XP.ParameterListContext { XsOrigin: { } lo } list && list._Params.Count > 0 && list._Params[0] == par;
                Assert.Equal(expected, first);
                seen.Add(first);
            }
            Assert.Equal(2, seen.Count);
            // the parameters of an indexed property are in a propertyParameterList
            Assert.Contains(parameters, p => p.Parent is XP.PropertyParameterListContext);
        }

        [Fact]
        public void PutMemberModifiers_IsInType_SameAsContextTest()
        {
            var nodes = Contexts(Bridge(DeclarationsSource)).Where(c => c.XsOrigin != null && (c is XP.MemberModifiersContext || c is XP.PropertyContext)).ToList();
            var inInterface = new HashSet<bool>();
            var inStructure = new HashSet<bool>();
            foreach (var ctx in nodes)
            {
                var interfaceMember = Core.IsInType(ctx.XsNode!, XsSyntaxKind.InterfaceDeclaration);
                Assert.True(ctx.isInInterface() == interfaceMember, ctx.GetType().Name + " at " + ctx.Start.Line);
                inInterface.Add(interfaceMember);
                var structureMember = Core.IsInType(ctx.XsNode!, XsSyntaxKind.StructureDeclaration);
                Assert.True(ctx.isInStructure() == structureMember, ctx.GetType().Name + " at " + ctx.Start.Line);
                inStructure.Add(structureMember);
            }
            Assert.Equal(2, inInterface.Count);
            Assert.Equal(2, inStructure.Count);
            Assert.Contains(nodes, c => c is XP.MemberModifiersContext);
            Assert.Contains(nodes, c => c is XP.PropertyContext);
        }

        private const string XppNamespaceSource =
            "BEGIN NAMESPACE Outer\r\n" +
            "BEGIN NAMESPACE Inner\r\n" +
            "CLASS Foo\r\nEXPORTED:\r\nMETHOD Bar\r\nENDCLASS\r\n" +
            "METHOD Foo:Bar\r\nRETURN SELF\r\n" +
            "FUNCTION F() AS INT\r\nRETURN 1\r\n" +
            "END NAMESPACE\r\n" +
            "END NAMESPACE\r\n";

        [Fact]
        public void ExitNamespace_IsXppMethodEntity_SameAsContextTest()
        {
            var namespaces = Contexts(Bridge(XppNamespaceSource, "XPP")).OfType<XP.Namespace_Context>().Where(c => c.XsOrigin != null).ToList();
            Assert.Equal(2, namespaces.Count);
            var seen = new HashSet<bool>();
            foreach (var ns in namespaces)
            {
                var (_, entities) = Core.NamespaceParts(ns.XsOrigin!);
                Assert.Equal(ns._Entities.Count, entities.Count);
                for (int i = 0; i < entities.Count; i++)
                {
                    var isMethod = Core.IsXppMethodEntity(entities[i]);
                    // the ANTLR test in ExitNamespace_ of the XBase++ transformation
                    Assert.Equal(ns._Entities[i].GetChild(0) is XP.XppmethodContext, isMethod);
                    Assert.Same(ns._Entities[i], entities[i].Context);
                    seen.Add(isMethod);
                }
            }
            Assert.Equal(2, seen.Count);
        }

        [Theory]
        [InlineData("BEGIN NAMESPACE Outer\r\nBEGIN NAMESPACE Inner.Deep\r\nFUNCTION F() AS INT\r\nRETURN 1\r\nEND NAMESPACE\r\nEND NAMESPACE\r\n")]
        [InlineData("NAMESPACE Flat\r\nFUNCTION F() AS INT\r\nRETURN 1\r\n")]
        public void LowerNamespace_FullNameAndFileScoped_SameAsContext(string source)
        {
            var namespaces = Contexts(Bridge(source)).OfType<XP.Namespace_Context>().Where(c => c.XsOrigin != null).ToList();
            Assert.NotEmpty(namespaces);
            foreach (var ns in namespaces)
            {
                var (name, _) = Core.NamespaceParts(ns.XsOrigin!);
                Assert.Equal(ns.Name.GetText(), name);
                Assert.Equal(Core.NamespaceFullName(ns, name), Core.NamespaceFullName(ns.XsNode!, name));
                Assert.Equal(ns.IsFileScopedNamespace, Core.IsFileScopedNamespace(ns.XsOrigin!));
            }
        }
    }
}
