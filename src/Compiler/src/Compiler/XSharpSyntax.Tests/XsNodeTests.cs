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

        // ---------------------------------------------------------------- the XNode of the transformed nodes

        private const string FunctionSource = "FUNCTION F() AS INT\r\nLOCAL x := 1 AS INT\r\nRETURN x + 1\r\n";
        private const string MemvarSource = "MEMVAR m\r\nFUNCTION F()\r\nPRIVATE p := 1\r\nm := p\r\nRETURN m\r\n";
        private const string PartialAccessAssignSource =
            "PARTIAL CLASS C\r\nACCESS A AS INT\r\nRETURN 1\r\nEND CLASS\r\nPARTIAL CLASS C\r\nASSIGN A(v AS INT)\r\nEND CLASS\r\n";

        /// <summary>The parse options of a compile: the default parser mode of the command line (xs) or antlr.</summary>
        private static XSharpParseOptions CompileOptions(XSharpDialect dialect, string parserMode, bool memvars = false)
        {
            var x = new XSharpSpecificCompilationOptions
            {
                Dialect = dialect,
                NoStdDef = true,
                MemVars = memvars,
                RuntimeAssemblies = dialect == XSharpDialect.Core ? RuntimeAssemblies.None : RuntimeAssemblies.XSharpCore | RuntimeAssemblies.XSharpRT,
                ParserMode = parserMode,
                LexerMode = parserMode == "antlr" ? "antlr" : "native",
            };
            return (XSharpParseOptions)XSharpParseOptions.Default.WithXSharpSpecificOptions(x);
        }

        /// <summary>The tree of a full parse and transformation (XSharpLanguageParser) of one file.</summary>
        private static LanguageService.CodeAnalysis.SyntaxTree Compile(string source, XSharpDialect dialect, string parserMode, bool memvars = false)
            => SyntaxFactory.ParseSyntaxTree(source, CompileOptions(dialect, parserMode, memvars), "xsnode.prg");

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
        public void FactTable_CoversEveryParameterlessFact()
        {
            var expected = typeof(IXNodeFacts).GetProperties().Concat(typeof(IXParseTree).GetProperties())
                .Where(p => p.Name != nameof(IXParseTree.CsNode) && p.GetIndexParameters().Length == 0)
                .Select(p => p.Name).OrderBy(n => n, System.StringComparer.Ordinal);
            Assert.Equal(expected, XsFactsCheck.FactNames.OrderBy(n => n, System.StringComparer.Ordinal));
        }
    }
}
