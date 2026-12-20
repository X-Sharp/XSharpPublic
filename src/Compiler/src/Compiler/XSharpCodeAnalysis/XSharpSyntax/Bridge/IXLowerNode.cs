//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable
using Antlr4.Runtime;

namespace LanguageService.CodeAnalysis.XSharp.SyntaxParser
{
    /// <summary>
    /// What a helper of the tree transformation that is shared by the ANTLR path and the side-object path sets on a node: its first
    /// and last token and its sequence point. Implemented by the contexts and by their side objects
    /// (<see cref="global::XSharp.Syntax.Bridge.XsNode"/>), which write through to their context while contexts exist.
    /// </summary>
    internal interface IXLowerNode : IXParseTree
    {
        IToken Start { get; set; }
        IToken Stop { get; set; }
        void SetSequencePoint();
        void SetSequencePoint(IToken next);
        void SetSequencePoint(IToken start, IToken end);
        void ClearSequencePoint();
    }

    public partial class XSharpParserRuleContext : IXLowerNode
    {
    }
}
