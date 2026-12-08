//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using Microsoft.CodeAnalysis;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// Base class of the generated green (immutable, position independent) X# nodes.
    /// Tokens (<see cref="XsGreenToken"/>) and trivia (<see cref="XsGreenTrivia"/>) derive from <see cref="GreenNode"/> directly.
    /// </summary>
    internal abstract class XsGreenNode : GreenNode
    {
        protected XsGreenNode(XsSyntaxKind kind)
            : base((ushort)kind)
        {
        }

        protected XsGreenNode(XsSyntaxKind kind, DiagnosticInfo[]? diagnostics, SyntaxAnnotation[]? annotations)
            : base((ushort)kind, diagnostics, annotations)
        {
        }

        public XsSyntaxKind Kind => (XsSyntaxKind)RawKind;

        public override string Language => "XSharp";

        public override string KindText => Kind.ToString();

        public override bool IsTriviaWithEndOfLine() => false;

        /// <summary>Separators of separated lists are commas.</summary>
        public override SyntaxToken CreateSeparator(SyntaxNode element)
            => new SyntaxToken(new XsGreenToken(XsSyntaxKind.COMMA, ",", null, null));

        /// <summary>The parser has no structured trivia.</summary>
        public override SyntaxNode GetStructure(SyntaxTrivia parentTrivia) => throw new NotSupportedException();
    }
}
