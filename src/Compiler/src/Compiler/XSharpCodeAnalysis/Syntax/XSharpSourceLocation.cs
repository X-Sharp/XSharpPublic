//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable
using System;
using System.IO;
using Antlr4.Runtime;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis.Text;
using Roslyn.Utilities;

namespace Microsoft.CodeAnalysis
{

    /// <summary>
    /// A program location in source code.
    /// </summary>
    internal sealed class XSharpSourceLocation : Location, IEquatable<XSharpSourceLocation>
    {
        private readonly TextSpan _sourceSpan;
        private readonly FileLinePositionSpan _lineSpan;
        private readonly SyntaxTree _syntaxTree;

        void GetSpans(IToken start, IToken end, out FileLinePositionSpan lineSpan, out TextSpan sourceSpan)
        {
            // After a syntax error the parser may leave a rule without a stop token, or with a stop token
            // before its start token (an unterminated DO CASE for example). A negative width throws in
            // TextSpan and the compiler stopped with FailFast while reporting the syntax error.
            // The tokens can also come from different files: a rule that starts in an include file and ends
            // in the source file.
            if (end == null || end.StopIndex < start.StartIndex || !ReferenceEquals(end.InputStream, start.InputStream))
            {
                end = start;
            }
            if (start.Type == XSharpLexer.EOF && end.Type == XSharpLexer.EOF)
            {
                var lp = new LinePosition(0, 0);
                sourceSpan = new TextSpan(start.StartIndex, 0);
                lineSpan = new FileLinePositionSpan(start.InputStream.SourceName, new LinePositionSpan(lp, lp));
                return;
            }
            var lp1 = new LinePosition(start.Line - 1, start.Column);
            var lp2 = lp1;
            // The end of statement at the end of a file without a final line break has no width.
            var width = Math.Max(end.StopIndex - start.StartIndex, 0);
            if (width > 0)
            {
                lp2 = new LinePosition(end.Line - 1, end.Column + end.Text.Length - 1);
            }
            sourceSpan = new TextSpan(start.StartIndex, width);
            lineSpan = new FileLinePositionSpan(start.InputStream.SourceName, new LinePositionSpan(lp1, lp2));
        }

        internal XSharpSourceLocation(IToken token, SyntaxTree syntaxTree)
        {
            _syntaxTree = syntaxTree;
            GetSpans(token, token, out _lineSpan, out _sourceSpan);
        }
        /// <summary>
        /// The start of the source file
        /// </summary>
        internal XSharpSourceLocation(SyntaxTree syntaxTree)
        {
            _syntaxTree = syntaxTree;
            _sourceSpan = new TextSpan(0, 0);
            _lineSpan = new FileLinePositionSpan(syntaxTree.FilePath, default(LinePositionSpan));
        }
        internal XSharpSourceLocation(XSharpParserRuleContext context, SyntaxTree syntaxTree)
        {
            _syntaxTree = syntaxTree;
            GetSpans(context.Start, context.Stop, out _lineSpan, out _sourceSpan);
        }
        public override SyntaxTree SourceTree => _syntaxTree;
        public override TextSpan SourceSpan => _sourceSpan;
        public override FileLinePositionSpan GetLineSpan() => _lineSpan;
        public override FileLinePositionSpan GetMappedLineSpan() => _lineSpan;
        public override LocationKind Kind => LocationKind.SourceFile;
        public override bool Equals(object obj) => this.Equals(obj as XSharpSourceLocation);
        public bool Equals(XSharpSourceLocation obj)
        {
            if (ReferenceEquals(obj, this))
            {
                return true;
            }

            return obj != null
                && _sourceSpan == obj._sourceSpan
                && _lineSpan.Equals(obj._lineSpan);
        }

        public override int GetHashCode()
        {
            return Hash.Combine(_lineSpan.GetHashCode(), _sourceSpan.GetHashCode());
        }
    }
}
