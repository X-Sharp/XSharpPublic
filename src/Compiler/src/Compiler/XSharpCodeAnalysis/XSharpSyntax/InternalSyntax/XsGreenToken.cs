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
    /// Green (immutable, position independent) token: kind, text and optional leading / trailing trivia.
    /// FullWidth = leading trivia + text + trailing trivia. Trivia is either a single <see cref="XsGreenTrivia"/>
    /// or a list node of trivia.
    /// </summary>
    internal sealed class XsGreenToken : GreenNode
    {
        private readonly string _text;
        private readonly GreenNode? _leading;
        private readonly GreenNode? _trailing;
        private readonly bool _isUnexpected;

        internal XsGreenToken(XsSyntaxKind kind, string text, GreenNode? leading, GreenNode? trailing, bool isMissing = false, bool isUnexpected = false)
            : base((ushort)kind, text.Length)
        {
            _text = text;
            _isUnexpected = isUnexpected;
            if (leading != null)
            {
                AdjustFlagsAndWidth(leading);
                _leading = leading;
            }
            if (trailing != null)
            {
                AdjustFlagsAndWidth(trailing);
                _trailing = trailing;
            }
            if (!isMissing)
            {
                SetFlags(NodeFlags.IsNotMissing);
            }
            if (isMissing || isUnexpected)
            {
                SetFlags(XsParseDiagnostics.ErrorMark);     // inherited upwards: GetParseDiagnostics skips subtrees without it
            }
        }

        /// <summary>A zero-width token that was not present in the source (error recovery).</summary>
        public static XsGreenToken Missing(XsSyntaxKind kind) => new XsGreenToken(kind, string.Empty, null, null, isMissing: true);

        /// <summary>
        /// The token is present and kept in its node, but the options do not allow it there (a memvar statement keyword without the
        /// memvar option in a Compiler mode parse): XsParseDiagnostics reports it as an error on the token's span.
        /// </summary>
        public bool IsUnexpected => _isUnexpected;

        /// <summary>This token with <see cref="IsUnexpected"/> set (same kind, text and trivia).</summary>
        public XsGreenToken AsUnexpected() => _isUnexpected ? this : new XsGreenToken(Kind, _text, _leading, _trailing, IsMissing, isUnexpected: true);

        public XsSyntaxKind Kind => (XsSyntaxKind)RawKind;

        /// <summary>The token text without trivia.</summary>
        public string Text => _text;

        public GreenNode? LeadingTrivia => _leading;

        public GreenNode? TrailingTrivia => _trailing;

        // IsMissing is inherited from GreenNode (flag IsNotMissing is not set for missing tokens).

        public override string Language => "XSharp";

        public override string KindText => Kind.ToString();

        public override bool IsToken => true;

        public override bool IsTriviaWithEndOfLine() => false;

        public override object? GetValue() => _text;

        public override string GetValueText() => _text;

        public override GreenNode? GetLeadingTriviaCore() => _leading;

        public override GreenNode? GetTrailingTriviaCore() => _trailing;

        public override int GetLeadingTriviaWidth() => _leading?.FullWidth ?? 0;

        public override int GetTrailingTriviaWidth() => _trailing?.FullWidth ?? 0;

        public override GreenNode WithLeadingTrivia(GreenNode? trivia)
            => new XsGreenToken(Kind, _text, trivia, _trailing, IsMissing, _isUnexpected);

        public override GreenNode WithTrailingTrivia(GreenNode? trivia)
            => new XsGreenToken(Kind, _text, _leading, trivia, IsMissing, _isUnexpected);

        protected override void WriteTokenTo(TextWriter writer, bool leading, bool trailing)
        {
            if (leading && _leading != null)
            {
                _leading.WriteTo(writer);
            }
            writer.Write(_text);
            if (trailing && _trailing != null)
            {
                _trailing.WriteTo(writer);
            }
        }

        internal override GreenNode? GetSlot(int index) => throw new InvalidOperationException("Tokens have no slots");

        internal override GreenNode SetAnnotations(SyntaxAnnotation[]? annotations) => throw new NotSupportedException();

        internal override GreenNode SetDiagnostics(DiagnosticInfo[]? diagnostics) => throw new NotSupportedException();

        public override SyntaxNode GetStructure(SyntaxTrivia parentTrivia) => throw new NotSupportedException();

        public override SyntaxToken CreateSeparator(SyntaxNode element) => throw new NotSupportedException();

        internal override SyntaxNode CreateRed(SyntaxNode? parent, int position) => throw new NotSupportedException();
    }
}
