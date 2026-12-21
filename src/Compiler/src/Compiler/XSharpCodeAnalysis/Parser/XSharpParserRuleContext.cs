//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable
using System.Collections.Generic;
using Microsoft.CodeAnalysis;
using Antlr4.Runtime;
using Antlr4.Runtime.Tree;
using Microsoft.CodeAnalysis.CSharp.Syntax;
using InternalSyntax = Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax;
using Microsoft.CodeAnalysis.CSharp;
using System;
using MCT = Microsoft.CodeAnalysis.Text;

namespace LanguageService.CodeAnalysis.XSharp.SyntaxParser
{
    public partial class XSharpParserRuleContext : ParserRuleContext, IXParseTree, IFormattable
    {
        public XSharpParserRuleContext() : base()
        {

        }
        public XSharpParserRuleContext XParent => (XSharpParserRuleContext)Parent;
        public XSharpToken XStart => Start as XSharpToken;

#if !VSPARSER

        public SyntaxTriviaList ParseTrivia(String comments) => TriviaOf(comments);

        private static SyntaxTriviaList TriviaOf(String comments)
        {
            var source = MCT.SourceText.From(comments);
            using var lexer = new InternalSyntax.Lexer(source, CSharpParseOptions.Default);
            return lexer.LexSyntaxLeadingTrivia();

        }
        public SyntaxTriviaList GetFunctionDoc(CSharpSyntaxNode node, CompilationUnitSyntax cu) => FunctionDoc(node, cu);

        /// <summary>
        /// <see cref="GetFunctionDoc"/>: it depends on the generated node only, not on the context, so the side objects of the new
        /// tree answer it the same way.
        /// </summary>
        internal static SyntaxTriviaList FunctionDoc(CSharpSyntaxNode node, CompilationUnitSyntax cu)
        {
            // We only generate the function doc for the default tree to avoid generating an empty line for every prg file.
            if (node is ClassDeclarationSyntax && node.XDefaultTree)
            {
                var options = (CSharpParseOptions)cu.SyntaxTree.Options;
                var modName = options.CommandLineArguments.CompilationOptions.ModuleName;
                return TriviaOf($"/// <summary>This compiler generated class contains all the functions, globals and defines that are defined in the {modName} assembly. </summary>");
            }
            else if (node is MethodDeclarationSyntax mdecl)
            {
                if (mdecl.Parent is ClassDeclarationSyntax cds &&
                    cds.Identifier.Text.Contains("<"))
                {
                    // Suppress comment for methods in the <Module> class.
                    return default;
                }
                var id = mdecl.Identifier.Text;
                string summary;
                if (id.Contains("$Init"))
                {
                    summary = "Compiler generated helper method that calls Init Procedures.";
                }
                else if (id.Contains("$Exit"))
                {
                    summary = "Compiler generated helper method that calls Exit Procedures.";
                }
                else
                {
                    summary = "Compiler generated helper method.";
                }
                return TriviaOf("/// <summary>" + summary + "</summary>");
            }
            else if (node is MemberDeclarationSyntax && node is not ClassDeclarationSyntax)
            {
                var summary = "Compiler generated member";
                return TriviaOf("/// <summary>" + summary + "</summary>");
            }
            return default;
        }
        public SyntaxTriviaList GetLeadingTrivia(CSharpSyntaxNode parent, CompilationUnitSyntax cu) => LeadingTrivia(parent, cu);

        /// <summary>
        /// <see cref="GetLeadingTrivia"/>: it reads the facts of the generated node (its first token, IsDefine), not the context, so
        /// the side objects of the new tree answer it the same way.
        /// </summary>
        internal static SyntaxTriviaList LeadingTrivia(CSharpSyntaxNode parent, CompilationUnitSyntax cu)
        {
            if (parent is MethodDeclarationSyntax mdecl && mdecl.Identifier.Text.Contains("$"))
            {
                return default;
            }
            if (cu != null)
            {
                var options = (CSharpParseOptions)cu.SyntaxTree.Options;
                if (cu.HasDocComments || options.TargetDLL != XSharpTargetDLL.Other)
                {
                    var start = parent.XFacts?.FirstToken as XSharpToken;
                    if (start != null)
                    {
                        // we have stored the XML comments of an entity in the first token of the ContextNode
                        if (start.HasXmlComments)
                        {
                            return TriviaOf(start.XmlComments);
                        }
                        if (start.SourceSymbol != null && start.SourceSymbol.HasXmlComments)
                        {
                            return TriviaOf(start.SourceSymbol.XmlComments);
                        }
                    }
                }
                if (parent is PropertyDeclarationSyntax propdecl)
                {
                    var acc = propdecl.AccessorList;
                    for (int i = 0; i < acc.Accessors.Count; i++)
                    {
                        var accessor = acc.Accessors[i];
                        var start = accessor.XFacts?.FirstToken as XSharpToken;
                        if (start?.HasXmlComments == true)
                        {
                            return TriviaOf(start.XmlComments);
                        }
                    }
                }
            }
            if (parent is FieldDeclarationSyntax fdecl)
            {
                if (fdecl.XFacts?.IsDefine == true)
                {
                    return TriviaOf("/// <exclude />");
                }
            }
            return default;
        }

#endif
        public XSharpParserRuleContext(Antlr4.Runtime.ParserRuleContext parent, int state) : base(parent, state)
        {

        }

        public override IErrorNode AddErrorNode(IToken badToken)
        {
            var t = new XTerminalNodeImpl(badToken);
            AddChild(t);
            t.parent = this;
            return t;
        }
        public object CsNode { get; set; }
        public string SourceFileName { get { return XStart?.SourceName; } }
#if !VSPARSER

        internal bool ContainsCast
        {
            get
            {
                switch (this)
                {
                    case XSharpParser.VoCastExpressionContext:
                    case XSharpParser.VoConversionExpressionContext:
                    case XSharpParser.TypeCastContext:
                        return true;
                    default:
                        if (this.children != null)
                        {
                            foreach (var child in this.children)
                            {
                                if (child is XSharpParserRuleContext rule)
                                {
                                    if (rule.ContainsCast)
                                        return true;
                                }
                            }
                        }
                        return false;
                }
            }
        }
        internal InternalSyntax.CSharpSyntaxNode CSharpSyntaxNode
        {
            get
            {
                return CsNode as InternalSyntax.CSharpSyntaxNode;
            }
        }

        internal InternalSyntax.CompilationUnitSyntax CompilationUnit
        {
            get
            {
                var node = this;
                while (node.Parent != null)
                {
                    node = node.Parent as XSharpParserRuleContext;
                }
                if (node != null && node.CsNode != null)
                {
                    return node.CsNode as InternalSyntax.CompilationUnitSyntax;
                }
                return null;
            }
        }
        public Location GetLocation(SyntaxTree syntaxTree)
        {
            return new XSharpSourceLocation(Start, Stop, syntaxTree);
        }

#endif

        public string SourceText
        {
            get
            {
                // collect all children recursively.
                // we can't go to the source file because
                // there might be tokens in the tree that are generated by the preprocessor
                var list = new List<IToken>();
                addChildren(this, list);
                return TokensText(list);
            }
        }

        /// <summary>The source text of <paramref name="tokens"/>, with their leading trivia (<see cref="SourceText"/>).</summary>
        internal static string TokensText(IList<IToken> tokens)
        {
            var result = new System.Text.StringBuilder();
            foreach (var token in tokens)
            {
                if (token is XSharpToken xt && xt.HasTrivia)
                {
                    // append leading trivia
                    foreach (var triviatoken in xt.Trivia)
                    {
                        bool skip = false;
                        switch (triviatoken.Type)
                        {
                            case XSharpLexer.LINE_CONT:
                                skip = true;
                                break;
                            case XSharpLexer.WS:
                                skip = triviatoken.Text == "\r\n";
                                break;
                        }
                        if (!skip)
                        {
                            result.Append(triviatoken.Text);
                        }
                    }
                }
                result.Append(token.Text);
            }
            return result.ToString();
        }
        private void addChildren(IParseTree tree, List<IToken> tokens)
        {
            for (int i = 0; i < tree.ChildCount; i++)
            {
                var child = tree.GetChild(i);
                if (child is ITerminalNode term)
                {
                    tokens.Add(term.Symbol);
                }
                else if (child is IParseTree ctree)
                {
                    addChildren(ctree, tokens);
                }
            }
        }

        int iBPLength = -1;
        int iBpStart = -1;
        public int Position
        {
            get
            {
                if (iBpStart >= 0)
                    return iBpStart;
                return Start.StartIndex;
            }
        }
        public int Column => Start.Column;
        public int FullWidth
        {
            get
            {
                if (iBPLength > 0)
                    return iBPLength;
                if (Stop != null)
                    return Stop.StopIndex - Start.StartIndex + 1;
                else
                    return Start.StopIndex - Start.StartIndex + 1;

            }
        }
        public int Line { get { return XStart?.Line ?? 0; } }
        public XSharpToken SourceSymbol { get { return XStart?.SourceSymbol; } }
        public override string ToString()
        {
            /*return this.GetText();*/
            var s = this.GetType().ToString();
            return s.Substring(s.LastIndexOfAny(".+".ToCharArray()) + 1).Replace("Context", "");
        }
#if !VSPARSER
        // the side object (XsNode) keeps the state the transformation sets on the context, for its position facts: a moved first
        // or last token and a sequence point
        public override IToken Start
        {
            get => start;
            set
            {
                start = value;
                XsNode?.RecordStart(value);
            }
        }
        public override IToken Stop
        {
            get => stop;
            set
            {
                stop = value;
                XsNode?.RecordStop(value);
            }
        }

        public void SetSequencePoint(IToken start, IToken end)
        {
            SequencePointSpan(start, end, ref iBpStart, ref iBPLength);
            XsNode?.RecordSequencePoint(start, end);
        }

        public void SetSequencePoint(IToken next)
        {
            SequencePointLength(Start, next, ref iBPLength);
            XsNode?.RecordSequencePoint(next);
        }
        public void ClearSequencePoint()
        {
            iBpStart = -1;
            iBPLength = -1;
            XsNode?.RecordClearSequencePoint();
        }
        public void SetSequencePoint()
        {
            SequencePointSpan(Start, Stop, ref iBpStart, ref iBPLength);
            XsNode?.RecordSequencePoint();
        }

        /// <summary>The start and length of a sequence point from <paramref name="start"/> to <paramref name="end"/>.</summary>
        internal static void SequencePointSpan(IToken start, IToken end, ref int bpStart, ref int bpLength)
        {
            if (end != null && start != null)
            {
                bpStart = start.StartIndex;
                if (end.StopIndex >= start.StartIndex)
                {
                    bpLength = end.StopIndex - start.StartIndex + 1;
                }
                else if (end.StartIndex >= start.StartIndex)
                {
                    bpLength = end.StartIndex - start.StartIndex + 1;
                }
                else
                {
                    bpLength = 1;
                }
            }
        }

        /// <summary>The length of a sequence point from <paramref name="first"/> (the node's first token) up to <paramref name="next"/>.</summary>
        internal static void SequencePointLength(IToken first, IToken next, ref int bpLength)
        {
            if (next != null)
            {
                if (next.StartIndex > first.StartIndex)
                    bpLength = next.StartIndex - first.StartIndex;
                else if (next.StopIndex > first.StartIndex)
                    bpLength = next.StopIndex - first.StartIndex;
                else
                    bpLength = 1;
                if (bpLength < 0)
                    bpLength = 1;
            }
        }

        IToken GetLastToken(IParseTree pt)
        {
            if (pt is XSharpParserRuleContext rule)
                return rule.Stop;
            else if (pt is TerminalNodeImpl tni)
                return tni.Symbol;
            return null;
        }

        IToken AdjustLastToken(IToken Stop)
        {
            if (Stop.Type == XSharpLexer.EOS)
            {
                var child = this.GetChild(this.ChildCount - 1);
                Stop = GetLastToken(child);

                if (Stop.Type == XSharpLexer.EOS && this.ChildCount > 1)
                {
                    child = this.GetChild(ChildCount - 2);
                    Stop = GetLastToken(child);
                }
            }

            return Stop;
        }

        public void SetSequencePoint(ParserRuleContext end)
        {
            if (end is XSharpParser.EosContext)
            {
                var token = end.Start;
                token = AdjustLastToken(token);
                SetSequencePoint(this.Start, token);
                return;
            }
            else if (end != null)
            {
                if (end.Stop != null)
                {
                    SetSequencePoint(this.Start, end.Stop);
                    return;
                }
                else
                {
                    SetSequencePoint(this.Start, end.Start);
                    return;
                }
            }
            if (this.Stop != null)
            {
                SetSequencePoint(this.Start, this.Stop);
                return;
            }
            else
            {
                var last = this.Start;
                foreach (var child in children)
                {
                    var c = child as ParserRuleContext;
                    if (c != null)
                    {
                        if (c.Stop != null && c.Stop.StopIndex > last.StopIndex)
                        {
                            last = c.Stop;
                        }
                        else if (c.Start.StopIndex > last.StopIndex)
                        {
                            last = c.Start;
                        }
                    }
                }
                SetSequencePoint(this.Start, last);
            }
        }

        /// <summary>
        /// The sequence point up to an end of statement given as its context or its side object: what
        /// <see cref="SetSequencePoint(ParserRuleContext)"/> does with an <c>eos</c> context, or with null.
        /// </summary>
        internal void SetSequencePointToEos(IXLowerNode eos)
        {
            if (eos == null)
            {
                SetSequencePoint((ParserRuleContext)null);
                return;
            }
            SetSequencePoint(this.Start, AdjustLastToken(eos.Start));
        }

#endif
        public string ParentName
        {
            get
            {
                string name = "";
                if (Parent is XSharpParser.IEntityContext entity)
                {
                    name = entity.Name + ".";
                }
                else if (Parent.Parent is XSharpParser.IEntityContext entity2)
                {
                    name = entity2.Name + ".";
                }
                else if (Parent is XSharpParser.Namespace_Context ns)
                {
                    name = ns.Name.GetText() + ".";
                }
                return name;
            }
        }
        public string ToString(string format, IFormatProvider formatProvider)
        {
            return ToString();
        }
    }
}
