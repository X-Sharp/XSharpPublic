//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using System.Linq;
using System.Text;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using static XSharp.Syntax.Ide.XsParserConventions;

namespace XSharp.Syntax.Ide
{
    /// <summary>A pseudo-entity and the span it gets when a real entity follows it directly.</summary>
    internal sealed class PseudoEntity
    {
        public IdeEntity Entity { get; set; }

        /// <summary>
        /// Standalone attributes: the span up to the EOS of the attribute line. XsParser ends the previous entity at the last
        /// token it read before the next entity (WithEnd(tokenBefore), the Q11 convention); for an attribute line that is
        /// its EOS. Null for preprocessor entities: there XsParser's tokenBefore lies before the directive (quirk Q6).
        /// </summary>
        public IdeSpan SpanBeforeEntity { get; set; }
    }

    /// <summary>
    /// The pseudo-entities of XsParser: preprocessor directives (XsParser.ParsePPLine: #include, #define, #undef,
    /// #[x|y]command, #[x|y]translate) and standalone attribute lines (attributes followed by the end of the line,
    /// Parse: Kind.Attribute, quirk Q9). The new tree keeps directives as PreprocessorLineTrivia and attribute lines as
    /// SkippedTokensTrivia, as the first line of a SkippedEntity or (a global attribute line such as [assembly: ...]) as a
    /// GlobalAttributeDeclarationSyntax; their tokens are read again with
    /// <see cref="SourceLexer"/>. Spans are XsParser's GetSourceInfo ranges (TextRange constructor: inclusive end column).
    /// The entities are in document order.
    /// </summary>
    internal sealed class PseudoEntityBuilder
    {
        private readonly SourceText _text;
        private readonly List<PseudoEntity> _result = new List<PseudoEntity>();
        private readonly HashSet<int> _attributeStarts = new HashSet<int>();

        private PseudoEntityBuilder(XsSyntaxTree tree)
        {
            _text = tree.Text;
        }

        public static List<PseudoEntity> Build(XsSyntaxTree tree, TreeScan scan)
        {
            var builder = new PseudoEntityBuilder(tree);
            builder.Collect(tree, scan, tree.Root.DescendantNodes(n => n is not StatementBlockSyntax));
            return Ordered(builder._result);
        }

        /// <summary>
        /// The pseudo-entities of one member from its own scan (<see cref="TreeScan.Of(XsSyntaxTree, SyntaxNode, bool)"/>)
        /// and nodes, without the members of a container when <paramref name="excludeMembers"/> is set; not ordered (<see cref="Join"/>).
        /// </summary>
        public static List<PseudoEntity> BuildMember(XsSyntaxTree tree, SyntaxNode member, TreeScan scan, bool excludeMembers)
        {
            bool Own(SyntaxNode n) => n == member || !(excludeMembers && n is MemberDeclarationSyntax);
            var builder = new PseudoEntityBuilder(tree);
            builder.Collect(tree, scan, member.DescendantNodesAndSelf(n => n is not StatementBlockSyntax && Own(n)).Where(Own));
            return builder._result;
        }

        /// <summary>
        /// The pseudo-entities of the fragments of a tree in document order, as <see cref="Build"/> returns them: an attribute
        /// line read in two fragments is kept once (the first one, as <see cref="AddAttribute"/> keeps it within one).
        /// </summary>
        public static List<PseudoEntity> Join(IEnumerable<PseudoEntity> fragments)
        {
            var attributeStarts = new HashSet<int>();
            var result = new List<PseudoEntity>();
            foreach (var pseudo in fragments)
            {
                if (pseudo.SpanBeforeEntity == null || attributeStarts.Add(pseudo.Entity.Span.Start))
                {
                    result.Add(pseudo);
                }
            }
            return Ordered(result);
        }

        private static List<PseudoEntity> Ordered(List<PseudoEntity> pseudo) => pseudo.OrderBy(p => p.Entity.Span.Start).ToList();

        /// <summary>The directives and attribute lines of <paramref name="scan"/>, then the attribute lines of <paramref name="nodes"/>.</summary>
        private void Collect(XsSyntaxTree tree, TreeScan scan, IEnumerable<SyntaxNode> nodes)
        {
            for (int i = 0; i < scan.Items.Count; i++)
            {
                var item = scan.Items[i];
                switch (item.Kind)
                {
                    case XsSyntaxKind.PreprocessorLineTrivia:
                        AddDirective(scan.TokensOf(i));
                        break;
                    case XsSyntaxKind.SkippedTokensTrivia:
                        if (StartsLine(item.Start))
                        {
                            AddAttributeLines(scan.TokensOf(i));
                        }
                        break;
                }
            }
            foreach (var node in nodes)
            {
                switch (node)
                {
                    case SkippedEntitySyntax skipped:
                        // attribute lines in front of an entity the new parser skips are part of that SkippedEntity
                        if (skipped.Span.Length > 0 && StartsLine(skipped.SpanStart))
                        {
                            AddAttributeLines(SourceLexer.Lex(tree, skipped.SpanStart, skipped.Span.End));
                        }
                        break;
                    case GlobalAttributeDeclarationSyntax global:
                        // [assembly: ...] is a member of the new tree; XsParser takes it as a standalone attribute line (Q9)
                        AddAttributeLines(SourceLexer.Lex(tree, global.SpanStart, global.Span.End));
                        break;
                }
            }
        }

        /// <summary>Only white space in front of <paramref name="position"/> on its line.</summary>
        private bool StartsLine(int position)
        {
            var line = _text.Lines.GetLineFromPosition(position);
            for (int i = line.Start; i < position; i++)
            {
                if (!char.IsWhiteSpace(_text[i]))
                {
                    return false;
                }
            }
            return true;
        }

        // ---- preprocessor directives (XsParser.ParsePPLine) ----

        private void AddDirective(List<LexedToken> all)
        {
            var tokens = all.FindAll(t => t.IsParsed);
            if (tokens.Count == 0)
            {
                return;
            }
            var start = tokens[0];
            string kind;
            string name;
            LexedToken eol;
            switch ((XsSyntaxKind)start.Type)
            {
                case XsSyntaxKind.PP_INCLUDE:
                    {
                        // the texts of the tokens up to the EOS, trimmed, without the quotes
                        kind = "Include";
                        var sb = new StringBuilder();
                        eol = tokens.Count > 1 ? tokens[1] : start;
                        for (int i = 1; i < tokens.Count && tokens[i].Type != (int)XsSyntaxKind.EOS; i++)
                        {
                            eol = tokens[i];
                            sb.Append(eol.Text);
                        }
                        name = sb.ToString().Trim();
                        if (name.Length >= 2 && name.StartsWith("\"", System.StringComparison.Ordinal) && name.EndsWith("\"", System.StringComparison.Ordinal))
                        {
                            name = name.Substring(1, name.Length - 2);
                        }
                        break;
                    }
                case XsSyntaxKind.PP_DEFINE:
                case XsSyntaxKind.PP_UNDEF:
                case XsSyntaxKind.PP_COMMAND:
                case XsSyntaxKind.PP_TRANSLATE:
                    {
                        // the name is the token after the directive, or the first identifier when that is not one
                        kind = DirectiveKind(start);
                        name = tokens.Count > 1 ? tokens[1].Text : null;
                        bool hasId = tokens.Count > 1 && IsXsParserId(tokens[1].Type);
                        if (tokens.Count > 2 && tokens[1].Type == (int)XsSyntaxKind.BACKSLASH && IsXsParserId(tokens[2].Type))
                        {
                            name = tokens[2].Text;
                            hasId = true;
                        }
                        eol = start;
                        for (int i = 0; i < tokens.Count && tokens[i].Type != (int)XsSyntaxKind.EOS; i++)
                        {
                            eol = tokens[i];
                            if (!hasId && IsXsParserId(eol.Type))
                            {
                                name = eol.Text;
                                hasId = true;
                            }
                        }
                        break;
                    }
                default:
                    return;
            }
            _result.Add(new PseudoEntity { Entity = NewEntity(kind, name, all, start, eol) });
        }

        private static string DirectiveKind(LexedToken directive)
        {
            // the second character of #xcommand / #ycommand / #xtranslate / #ytranslate
            char c = directive.Text.Length > 1 ? char.ToUpperInvariant(directive.Text[1]) : ' ';
            switch ((XsSyntaxKind)directive.Type)
            {
                case XsSyntaxKind.PP_DEFINE:
                    return "Define";
                case XsSyntaxKind.PP_UNDEF:
                    return "Undefine";
                case XsSyntaxKind.PP_COMMAND:
                    return c == 'X' ? "XCommand" : c == 'Y' ? "YCommand" : "Command";
                default:
                    return c == 'X' ? "XTranslate" : c == 'Y' ? "YTranslate" : "Translate";
            }
        }

        // ---- standalone attributes (XsParser.ParseAttributes + Parse: attributes followed by EOS) ----

        private void AddAttributeLines(List<LexedToken> all)
        {
            var tokens = all.FindAll(t => t.IsParsed);
            int i = 0;
            while (i < tokens.Count)
            {
                // LBRKT ... RBRKT groups (up to the first RBRKT, as XsParser), while the next token is LBRKT
                int first = i;
                while (i < tokens.Count && tokens[i].Type == (int)XsSyntaxKind.LBRKT)
                {
                    i++;
                    while (i < tokens.Count && tokens[i].Type != (int)XsSyntaxKind.RBRKT && tokens[i].Type != (int)XsSyntaxKind.EOS)
                    {
                        i++;
                    }
                    if (i < tokens.Count && tokens[i].Type == (int)XsSyntaxKind.RBRKT)
                    {
                        i++;
                    }
                }
                if (i > first && i < tokens.Count && IsEndOfLine(tokens[i]))
                {
                    AddAttribute(all, tokens.GetRange(first, i - first), tokens[i]);
                }
                // continue with the next line
                while (i < tokens.Count && tokens[i].Type != (int)XsSyntaxKind.EOS)
                {
                    i++;
                }
                i++;
            }
        }

        /// <summary>
        /// An EOS of the source. The lexer adds an empty EOS at the end of its input: at the end of the trivia text that is
        /// not one (the line goes on, for example after a line continuation), unless the trivia ends the file.
        /// </summary>
        private bool IsEndOfLine(LexedToken token)
            => token.Type == (int)XsSyntaxKind.EOS && (token.Stop >= token.Start || token.Start >= _text.Length);

        private void AddAttribute(List<LexedToken> all, List<LexedToken> attributes, LexedToken eos)
        {
            if (!_attributeStarts.Add(attributes[0].Start))
            {
                return;     // already read (skipped tokens inside a SkippedEntity are seen twice)
            }
            var sb = new StringBuilder();
            foreach (var t in attributes)
            {
                sb.Append(Clean(t.Text));
            }
            var first = attributes[0];
            var last = attributes[attributes.Count - 1];
            var entity = NewEntity("Attribute", sb.ToString().Trim(), all, first, last);
            var end = _text.Lines.GetLinePosition(eos.Start);
            var before = new IdeSpan
            {
                StartLine = entity.Span.StartLine,
                StartColumn = entity.Span.StartColumn,
                // TextRange.WithEnd: exclusive end column
                EndLine = end.Line,
                EndColumn = end.Character + eos.Text.Length,
                Start = entity.Span.Start,
                Stop = eos.Stop,
            };
            _result.Add(new PseudoEntity { Entity = entity, SpanBeforeEntity = before });
        }

        // ---- shared ----

        /// <summary>A single-line global pseudo-entity from <paramref name="start"/> to <paramref name="end"/> (XsParser.GetSourceInfo).</summary>
        private IdeEntity NewEntity(string kind, string name, List<LexedToken> all, LexedToken start, LexedToken end)
        {
            var s = _text.Lines.GetLinePosition(start.Start);
            var e = _text.Lines.GetLinePosition(end.Start);
            return new IdeEntity
            {
                Kind = kind,
                Name = NullIfEmpty(name),
                TypeName = UsualType,
                SingleLine = true,
                SourceCode = NullIfEmpty(Source(all, start, end)),
                Span = new IdeSpan
                {
                    StartLine = s.Line,
                    StartColumn = s.Character,
                    // TextRange(start, end): inclusive end column
                    EndLine = e.Line,
                    EndColumn = System.Math.Max(e.Character + end.Text.Length - 1, 0),
                    Start = start.Start,
                    Stop = end.Stop,
                },
            };
        }

        /// <summary>XsParser.GetSource: the texts of all tokens (every channel) from start to end.</summary>
        private static string Source(List<LexedToken> all, LexedToken start, LexedToken end)
        {
            var sb = new StringBuilder();
            foreach (var t in all)
            {
                if (t.Start >= start.Start && t.Start <= end.Start)
                {
                    sb.Append(t.Text);
                }
            }
            return sb.ToString();
        }
    }
}
