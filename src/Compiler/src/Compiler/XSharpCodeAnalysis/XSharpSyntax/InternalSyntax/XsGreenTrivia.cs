//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.IO;
using Microsoft.CodeAnalysis;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// Green (immutable, position independent) trivia node: whitespace, comments, line continuations,
    /// preprocessor lines and disabled text. A trivia node is a leaf that stores its text.
    /// </summary>
    internal sealed class XsGreenTrivia : GreenNode
    {
        private readonly string _text;

        internal XsGreenTrivia(XsSyntaxKind kind, string text, int markOffset = 0)
            : base((ushort)kind, text.Length)
        {
            _text = text;
            MarkOffset = markOffset < text.Length ? markOffset : 0;
            if (kind is XsSyntaxKind.SkippedTokensTrivia or XsSyntaxKind.NestingTooDeepTrivia)
            {
                SetFlags(XsParseDiagnostics.ErrorMark);     // inherited upwards: GetParseDiagnostics skips subtrees without it
            }
        }

        public XsSyntaxKind Kind => (XsSyntaxKind)RawKind;

        public string Text => _text;

        /// <summary>The offset in the text at which a <see cref="XsSyntaxKind.NestingTooDeepTrivia"/> is reported: the token that is nested too deeply.</summary>
        public int MarkOffset { get; }

        public override string Language => "XSharp";

        public override string KindText => Kind.ToString();

        public override bool IsTrivia => true;

        public override bool IsTriviaWithEndOfLine() => Kind == XsSyntaxKind.EndOfLineTrivia;

        public override string ToString() => _text;

        public override string ToFullString() => _text;

        protected override void WriteTriviaTo(TextWriter writer) => writer.Write(_text);

        internal override GreenNode? GetSlot(int index) => throw new InvalidOperationException("Trivia has no slots");

        internal override GreenNode SetAnnotations(SyntaxAnnotation[]? annotations) => throw new NotSupportedException();

        internal override GreenNode SetDiagnostics(DiagnosticInfo[]? diagnostics) => throw new NotSupportedException();

        public override SyntaxNode GetStructure(SyntaxTrivia parentTrivia) => throw new NotSupportedException();

        public override SyntaxToken CreateSeparator(SyntaxNode element) => throw new NotSupportedException();

        internal override SyntaxNode CreateRed(SyntaxNode? parent, int position) => throw new NotSupportedException();
    }
}
