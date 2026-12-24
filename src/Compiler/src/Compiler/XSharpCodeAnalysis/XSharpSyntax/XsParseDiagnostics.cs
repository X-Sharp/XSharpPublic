//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.Text;

namespace XSharp.Syntax
{
    /// <summary>
    /// Parse diagnostics of an <see cref="XsSyntaxTree"/>. The parser does not store diagnostics: every syntax error
    /// leaves a mark in the (lossless) tree, and the diagnostics are derived from those marks on demand.
    /// </summary>
    /// <remarks>
    /// <list type="bullet">
    /// <item>A missing token (<see cref="SyntaxToken.IsMissing"/>) reports ERR_SyntaxError (XS1003, "Syntax error, 'x'
    /// expected") at its zero-width position. A missing EOS is not reported: the parser only creates one at end of file,
    /// where the last line legitimately has no line break, or inside an end clause whose keyword is reported.</item>
    /// <item>A <see cref="XsSyntaxKind.SkippedTokensTrivia"/> reports ERR_UnexpectedToken (XS1073, "Unexpected token 'x'")
    /// on the skipped text (without surrounding whitespace).</item>
    /// <item>A <see cref="SkippedEntitySyntax"/> reports ERR_ParserError (XS9002, "Parser: ...") on its tokens without
    /// the final EOS. Nothing inside a skipped entity is reported again.</item>
    /// <item>A token marked unexpected (<see cref="InternalSyntax.XsGreenToken.IsUnexpected"/>: present and kept in its node, but
    /// not allowed by the options, such as the keyword of a memvar statement without the memvar option in a Compiler mode
    /// parse, or the first token of an Ide mode UDC line on which no rule of the rule set matches) reports ERR_ParserError (XS9002)
    /// on the token.</item>
    /// <item>A <see cref="XsSyntaxKind.CommandTextTrivia"/> (a ';' in front of a statement, the rest of an END line that a standard-header
    /// command removes) reports nothing.</item>
    /// <item>A broken directive line the native lex dropped or found (<see cref="XsSyntaxTree.DirectiveErrors"/>,
    /// not a mark in the tree: the lex records it and an incremental reparse moves it) reports one error on the line, its code per
    /// kind (<see cref="CreateDirective"/>); not on a lexer-only tree.</item>
    /// <item>A <see cref="XsSyntaxKind.NestingTooDeepTrivia"/> (the rest of a member beyond the parser's nesting budget) reports
    /// ERR_ParserError (XS9002, "Parser: the code is nested too deeply here; ...") at the token at which the limit was hit, also as the one token of a skipped
    /// entity (a whole member), which then reports nothing else.</item>
    /// </list>
    /// Because the diagnostics are a function of the tree, a tree assembled from reused and re-parsed green nodes
    /// (incremental parsing) has the right diagnostics without any bookkeeping. The codes are the ones the ANTLR
    /// pipeline reports for the same situations (XSharpParseErrorAnalysis / XSharpLanguageParser).
    /// </remarks>
    internal static class XsParseDiagnostics
    {
        /// <summary>
        /// Green flag of the four error marks (missing token, unexpected token, skipped-tokens trivia, skipped entity). Roslyn's
        /// ContainsSkippedText bit is reused: it is inherited upwards when a parent green node is built, so a subtree
        /// without it has no diagnostics and <see cref="Collect"/> does not walk it. The walk then costs in proportion to
        /// the marked paths, not to the file: a keystroke in a 10,000-line file without errors costs almost nothing.
        /// </summary>
        internal const GreenNode.NodeFlags ErrorMark = GreenNode.NodeFlags.ContainsSkippedText;

        private static bool HasErrorMark(SyntaxNodeOrToken item) => (item.UnderlyingNode!.Flags & ErrorMark) != 0;

        public static ImmutableArray<Diagnostic> Collect(XsSyntaxTree tree)
        {
            var marks = CollectMarks(tree);
            var directives = CollectDirectives(tree);
            if (directives.IsEmpty)
            {
                return marks;
            }
            // the broken directive lines of the lex, merged in source order
            var all = new List<Diagnostic>(marks.Length + directives.Length);
            all.AddRange(marks);
            all.AddRange(directives);
            return all.OrderBy(d => d.Location.SourceSpan.Start).ToImmutableArray();
        }

        /// <summary>
        /// The diagnostics of the broken directive lines of <paramref name="tree"/> only (none on a lexer-only tree),
        /// in lex order: the one source of their texts for <see cref="Collect"/> and for the editor's squiggles (no dependency on
        /// <see cref="Diagnostic.Id"/> or the error code: the XS9150-9152 diagnostics have code 0).
        /// </summary>
        internal static ImmutableArray<Diagnostic> CollectDirectives(XsSyntaxTree tree)
        {
            var directives = tree.IsLexOnly ? ImmutableArray<InternalSyntax.XsDirectiveError>.Empty : tree.DirectiveErrors;
            if (directives.IsEmpty)
            {
                return ImmutableArray<Diagnostic>.Empty;
            }
            var builder = ImmutableArray.CreateBuilder<Diagnostic>(directives.Length);
            foreach (var error in directives)
            {
                builder.Add(CreateDirective(tree, error));
            }
            return builder.ToImmutable();
        }

        /// <summary>The ids of the diagnostics of <see cref="InternalSyntax.XsDirectiveError"/> that have no compiler error code.</summary>
        internal const string LineWithFileNameId = "XS9150";
        internal const string PragmaMalformedId = "XS9151";
        internal const string InIncludeFileId = "XS9152";

        private static readonly DiagnosticDescriptor s_lineWithFileName = DirectiveDescriptor(LineWithFileNameId,
            "The #line directive with a file name is not evaluated by the editor; the line is ignored");

        private static readonly DiagnosticDescriptor s_pragmaMalformed = DirectiveDescriptor(PragmaMalformedId,
            "Malformed #pragma directive; the line is ignored");

        private static readonly DiagnosticDescriptor s_inIncludeFile = DirectiveDescriptor(InIncludeFileId,
            "Include file has an invalid directive at line {0}");

        private static DiagnosticDescriptor DirectiveDescriptor(string id, string message)
            => new DiagnosticDescriptor(id, message, message, "Syntax", DiagnosticSeverity.Error, isEnabledByDefault: true);

        /// <summary>
        /// The diagnostic of a broken directive line, on its span: a bare <c>#line</c> is the compiler's
        /// ERR_InvalidLineNumber (XS1576); an <c>#include</c> with an invalid name, not found or not readable is the compiler's
        /// ERR_PreProcessorError (XS9003) with the preprocessor's texts; <c>#line n "file"</c> (XS9150), a malformed <c>#pragma</c>
        /// (XS9151) and an include with a broken line (XS9152) have no compiler error and get their own ids.
        /// </summary>
        private static Diagnostic CreateDirective(XsSyntaxTree tree, InternalSyntax.XsDirectiveError error)
        {
            var span = error.Span;
            var location = tree.GetLocation(span);
            switch (error.Kind)
            {
                case InternalSyntax.XsDirectiveErrorKind.LineWithoutNumber:
                    return new CSDiagnostic(new CSDiagnosticInfo(ErrorCode.ERR_InvalidLineNumber), location);
                case InternalSyntax.XsDirectiveErrorKind.LineWithFileName:
                    return Diagnostic.Create(s_lineWithFileName, location);
                case InternalSyntax.XsDirectiveErrorKind.PragmaWarningsMalformed:
                    return Diagnostic.Create(s_pragmaMalformed, location);
                case InternalSyntax.XsDirectiveErrorKind.InIncludeFile:
                    return Diagnostic.Create(s_inIncludeFile, location, error.IncludeLine);
                case InternalSyntax.XsDirectiveErrorKind.IncludePathInvalid:
                    return Create(tree, span, ErrorCode.ERR_PreProcessorError, "Invalid characters in the include file name '" + IncludeName(tree, span) + "'");
                case InternalSyntax.XsDirectiveErrorKind.IncludeUnreadable:
                    return Create(tree, span, ErrorCode.ERR_PreProcessorError, "Error reading include file '" + IncludeName(tree, span) + "'");
                default:
                    return Create(tree, span, ErrorCode.ERR_PreProcessorError, "Include file not found: '" + IncludeName(tree, span) + "'");
            }
        }

        /// <summary>
        /// The diagnostic is the one of a broken directive line of <paramref name="tree"/> (<see cref="CreateDirective"/>): no construct of
        /// the parser, so the IDE adapter does not list it as unsupported.
        /// </summary>
        internal static bool IsDirectiveDiagnostic(XsSyntaxTree tree, Diagnostic diagnostic)
        {
            var span = diagnostic.Location.SourceSpan;
            foreach (var error in tree.DirectiveErrors)
            {
                if (error.Span == span)
                {
                    return true;
                }
            }
            return false;
        }

        /// <summary>The name in the string literal of an <c>#include</c> line (the text between its first and its last double quote).</summary>
        private static string IncludeName(XsSyntaxTree tree, TextSpan span)
        {
            var text = tree.Text.ToString(span);
            int first = text.IndexOf('"');
            int last = text.LastIndexOf('"');
            return first >= 0 && last > first ? text.Substring(first + 1, last - first - 1) : text;
        }

        /// <summary>One syntax error of an error mark: where it is in the tree's text, its code and the argument of its message.</summary>
        internal readonly struct Mark
        {
            public Mark(TextSpan span, ErrorCode code, string argument)
            {
                Span = span;
                Code = code;
                Argument = argument;
            }

            public TextSpan Span { get; }
            public ErrorCode Code { get; }
            public string Argument { get; }
        }

        /// <summary>The diagnostics of the error marks in the tree (see the remarks of the class).</summary>
        private static ImmutableArray<Diagnostic> CollectMarks(XsSyntaxTree tree)
        {
            var marks = CollectMarkData(tree);
            var builder = ImmutableArray.CreateBuilder<Diagnostic>(marks.Count);
            foreach (var mark in marks)
            {
                builder.Add(Create(tree, mark.Span, mark.Code, mark.Argument));
            }
            return builder.MoveToImmutable();
        }

        /// <summary>
        /// The syntax errors of the error marks in the tree, in tree order, as data: <see cref="CollectMarks"/> makes the diagnostics
        /// of the editor from them, the compiler reports them at its own tokens (XSharp.Syntax.Bridge.CompilerBridge).
        /// </summary>
        internal static List<Mark> CollectMarkData(XsSyntaxTree tree)
        {
            var root = tree.Root;
            var builder = new List<Mark>();
            if (!HasErrorMark(root))
            {
                return builder;
            }
            foreach (var item in root.DescendantNodesAndTokens(n => n is not SkippedEntitySyntax && HasErrorMark(n)))
            {
                if (!HasErrorMark(item))
                {
                    continue;
                }
                if (item.IsNode)
                {
                    if (item.AsNode() is SkippedEntitySyntax skipped)
                    {
                        if (TooDeepTrivia(skipped) is { } tooDeep)
                        {
                            builder.Add(TooDeepMark(tooDeep));      // a member that ran out of the nesting budget
                        }
                        else
                        {
                            builder.Add(new Mark(SkippedEntitySpan(skipped), ErrorCode.ERR_ParserError,
                                "unexpected or unsupported entity '" + FirstLine(skipped.ToString()) + "'"));
                        }
                    }
                    continue;
                }
                var token = item.AsToken();
                foreach (var trivia in token.LeadingTrivia)
                {
                    if (trivia.Kind() == XsSyntaxKind.SkippedTokensTrivia && !IsTailBehindEndOfFileMarker(token, trivia))
                    {
                        var span = TrimmedSpan(trivia.ToFullString(), trivia.FullSpan.Start);
                        builder.Add(new Mark(span, ErrorCode.ERR_UnexpectedToken, FirstLine(trivia.ToFullString().Trim())));
                    }
                    else if (trivia.Kind() == XsSyntaxKind.NestingTooDeepTrivia)
                    {
                        builder.Add(TooDeepMark(trivia));
                    }
                }
                if (token.IsMissing && token.Kind() != XsSyntaxKind.EOS)
                {
                    builder.Add(new Mark(new TextSpan(token.SpanStart, 0), ErrorCode.ERR_SyntaxError, MissingTokenText(token)));
                }
                if (token.Node is InternalSyntax.XsGreenToken { IsUnexpected: true })
                {
                    builder.Add(new Mark(token.Span, ErrorCode.ERR_ParserError, UnexpectedTokenText(token)));
                }
            }
            return builder;
        }

        /// <summary>
        /// The message of a token the options do not allow where it stands (<see cref="InternalSyntax.XsGreenToken.IsUnexpected"/>):
        /// the keyword of a memvar statement without the memvar option, the keyword of a file-wide MEMVAR / FIELD line
        /// among the members of a type (Compiler mode), a mismatched accessor END keyword, the first token
        /// of an Ide mode command line on which no rule of the document's rule set matches. The default branch is reached by the one
        /// remaining producer: the AS / REF / OUT / ... modifier of a lambda parameter behind an untyped one (<c>{|a, b AS INT| a}</c>,
        /// ANTLR's error at the AS; <c>ParserLambdaTests.MixedTypedParams</c>); a new producer of unexpected tokens adds its case above.
        /// </summary>
        private static string UnexpectedTokenText(SyntaxToken token)
        {
            if (token.Parent is FileWideVariableDeclarationSyntax)
            {
                return "the file-wide declaration '" + token.Text + "' is not allowed among the members of a type";
            }
            if (token.Parent is UdcStatementSyntax)
            {
                // Ide mode: a command-shaped line on which no #command / #translate rule matches
                return "unknown command '" + token.Text + "'";
            }
            if (token.Parent is EndClauseSyntax { Parent: AccessorDeclarationSyntax accessor })
            {
                return "'END " + token.Text + "' does not close the accessor '" + accessor.Keyword.Text + "'";
            }
            switch (token.Kind())
            {
                case XsSyntaxKind.MEMVAR:
                case XsSyntaxKind.PARAMETERS:
                case XsSyntaxKind.PRIVATE:
                case XsSyntaxKind.PUBLIC:
                    return "the memvar statement '" + token.Text + "' needs the memvar option (/memvar)";
                default:
                    return "unexpected token '" + token.Text + "'";
            }
        }

        /// <summary>
        /// The unlexed tail of a file behind a DOS end-of-file marker (Ctrl-Z, 0x1A): the XSharpLexer stops there and the compiler
        /// ignores the rest without an error (C910, issue #1485), so the SkippedTokensTrivia that keeps it on the end-of-file token
        /// (<see cref="InternalSyntax.XsTokenAdapter"/>) reports nothing.
        /// </summary>
        internal static bool IsTailBehindEndOfFileMarker(SyntaxToken token, SyntaxTrivia trivia)
            => token.Kind() == XsSyntaxKind.EndOfFileToken && trivia.ToFullString().StartsWith("\u001a", System.StringComparison.Ordinal);

        private static Diagnostic Create(XsSyntaxTree tree, TextSpan span, ErrorCode code, string argument)
            => new CSDiagnostic(new CSDiagnosticInfo(code, argument), tree.GetLocation(span));

        /// <summary>
        /// The <see cref="XsSyntaxKind.NestingTooDeepTrivia"/> of a member that ran out of the parser's nesting budget outside a body
        /// (XsLanguageParser.ParseTooDeepMember: a skipped entity with one token that carries the member's text), null for any other skipped entity.
        /// </summary>
        internal static SyntaxTrivia? TooDeepTrivia(SkippedEntitySyntax skipped)
        {
            if (skipped.Tokens.Count != 1)
            {
                return null;
            }
            foreach (var trivia in skipped.Tokens[0].LeadingTrivia)
            {
                if (trivia.Kind() == XsSyntaxKind.NestingTooDeepTrivia)
                {
                    return trivia;
                }
            }
            return null;
        }

        /// <summary>The XS9002 of a <see cref="XsSyntaxKind.NestingTooDeepTrivia"/>: at the token at which the limit was hit (<see cref="InternalSyntax.XsGreenTrivia.MarkOffset"/>), up to the end of its line.</summary>
        private static Mark TooDeepMark(SyntaxTrivia trivia)
        {
            var text = trivia.ToFullString();
            int start = trivia.UnderlyingNode is InternalSyntax.XsGreenTrivia green ? green.MarkOffset : 0;
            int eol = text.IndexOfAny(new[] { '\r', '\n' }, start);
            var span = TrimmedSpan(text.Substring(start, (eol >= 0 ? eol : text.Length) - start), trivia.FullSpan.Start + start);
            return new Mark(span, ErrorCode.ERR_ParserError, InternalSyntax.XsLanguageParser.NestingTooDeepMessage);
        }

        private static TextSpan SkippedEntitySpan(SkippedEntitySyntax skipped)
        {
            int start = skipped.SpanStart;
            int end = start;
            foreach (var token in skipped.Tokens)
            {
                if (token.Kind() != XsSyntaxKind.EOS)
                {
                    end = token.Span.End;
                }
            }
            return TextSpan.FromBounds(start, end);
        }

        private static TextSpan TrimmedSpan(string text, int position)
        {
            int start = 0;
            int end = text.Length;
            while (start < end && char.IsWhiteSpace(text[start]))
            {
                start++;
            }
            while (end > start && char.IsWhiteSpace(text[end - 1]))
            {
                end--;
            }
            return TextSpan.FromBounds(position + start, position + end);
        }

        private static string FirstLine(string text)
        {
            text = text.Trim();
            int eol = text.IndexOfAny(new[] { '\r', '\n' });
            if (eol >= 0)
            {
                text = text.Substring(0, eol);
            }
            return text.Length > 60 ? text.Substring(0, 60) + "..." : text;
        }

        /// <summary>
        /// How a missing token is named in a message: <see cref="DisplayText"/>, except for the missing END of a type's END line,
        /// which names the whole line (END STRUCTURE, END INTERFACE; a class has the missing ENDCLASS, "END CLASS").
        /// </summary>
        private static string MissingTokenText(SyntaxToken token)
        {
            if (token.Kind() == XsSyntaxKind.END && token.Parent is { } endClause && (XsSyntaxKind)endClause.RawKind == XsSyntaxKind.EndClause)
            {
                switch ((XsSyntaxKind?)endClause.Parent?.RawKind)
                {
                    case XsSyntaxKind.StructureDeclaration:
                        return "END STRUCTURE";
                    case XsSyntaxKind.InterfaceDeclaration:
                        return "END INTERFACE";
                    case XsSyntaxKind.PropertyDeclaration:
                        return "END PROPERTY";          // Compiler mode
                    case XsSyntaxKind.EventDeclaration:
                        return "END EVENT";
                }
                if (endClause.Parent is AccessorDeclarationSyntax accessor)
                {
                    return "END " + accessor.Keyword.Text.ToUpperInvariant();
                }
            }
            if (token.Kind() == XsSyntaxKind.PLUS && token.Parent is OperatorDeclarationSyntax)
            {
                return "overloadable operator";         // OPERATOR (a AS C): no operator token behind OPERATOR (was "PLUS expected")
            }
            if (token.Parent is AccessorDeclarationSyntax a && a.Keyword == token)
            {
                return "accessor (GET, SET or INIT)";   // a multi-line property without accessors (Compiler mode)
            }
            return DisplayText(token.Kind());
        }

        /// <summary>How an expected token is named in a message.</summary>
        internal static string DisplayText(XsSyntaxKind kind)
        {
            switch (kind)
            {
                case XsSyntaxKind.ID:
                    return "identifier";
                case XsSyntaxKind.LT:
                    return "<";
                case XsSyntaxKind.GT:
                    return ">";
                case XsSyntaxKind.LPAREN:
                    return "(";
                case XsSyntaxKind.RPAREN:
                    return ")";
                case XsSyntaxKind.LBRKT:
                    return "[";
                case XsSyntaxKind.RBRKT:
                    return "]";
                case XsSyntaxKind.LCURLY:
                    return "{";
                case XsSyntaxKind.RCURLY:
                    return "}";
                case XsSyntaxKind.PIPE:
                    return "|";
                case XsSyntaxKind.COMMA:
                    return ",";
                case XsSyntaxKind.ASSIGN_OP:
                    return ":=";
                case XsSyntaxKind.ENDCLASS:
                    return "END CLASS";
                default:
                    return kind.ToString();
            }
        }
    }
}
