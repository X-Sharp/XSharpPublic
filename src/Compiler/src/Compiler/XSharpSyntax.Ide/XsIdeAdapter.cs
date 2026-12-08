//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;

namespace XSharp.Syntax.Ide
{
    /// <summary>Builds the neutral outline model of a source file from the new parser's tree (IDE mode).</summary>
    public static class XsIdeAdapter
    {
        /// <summary>ERR_SyntaxError ("'x' expected"), the diagnostic of a missing token (XsParseDiagnostics).</summary>
        private const int MissingTokenCode = 1003;

        /// <summary>
        /// Parses <paramref name="text"/> in IDE mode with the parse options of <see cref="IdeOptions.Dialect"/> and builds its model.
        /// The preprocessor evaluates #if/#ifdef with <see cref="IdeOptions.SourcePath"/> as the file for #include lookup.
        /// </summary>
        /// <param name="path">The path written to <see cref="IdeFile.Path"/>.</param>
        public static IdeFile Build(string text, string path, IdeOptions options)
        {
            if (options == null)
            {
                throw new ArgumentNullException(nameof(options));
            }
            var tree = ParseTree(text, options);
            var file = Build(tree, options);
            file.Path = path;
            return file;
        }

        /// <summary>The Ide mode tree of <paramref name="text"/> with the dialect, values, path and lexer (<see cref="IdeOptions.NativeLexer"/>) of <paramref name="options"/>.</summary>
        private static XsSyntaxTree ParseTree(string text, IdeOptions options)
            => XsSyntaxTree.ParseText(SourceText.From(text ?? ""), ParseOptionsFor(options.Dialect, options.VsValues), XsParseMode.Ide, options.SourcePath ?? "",
                skipBodies: false, InternalSyntax.XsUdcRulesMode.Build, options.Lexer);

        /// <summary>The model of a parsed tree; <see cref="IdeFile.Path"/> is the tree's file path.</summary>
        internal static IdeFile Build(XsSyntaxTree tree, IdeOptions options)
            => Build(tree, options, TreeScan.Of(tree));

        /// <summary>The model of a parsed tree, reading the trivia from <paramref name="scan"/> (one pass per tree).</summary>
        /// <param name="directiveStarts">
        /// When not null and <see cref="IdeOptions.Blocks"/> is on, receives the start of each directive the blocks are paired from, in
        /// document order (<see cref="IdeParseResult.DirectiveStarts"/>).
        /// </param>
        internal static IdeFile Build(XsSyntaxTree tree, IdeOptions options, TreeScan scan, List<int> directiveStarts = null)
        {
            var entities = EntityBuilder.Build(tree, PseudoEntityBuilder.Build(tree, scan));
            // the block walk collects the UDC statements for the unsupported regions; without blocks the regions walk the tree
            var udcStatements = options.Blocks && options.Unsupported ? new List<UdcStatementSyntax>() : null;
            var file = new IdeFile
            {
                Path = string.IsNullOrEmpty(tree.FilePath) ? null : tree.FilePath,
                Dialect = options.Dialect,
                Entities = entities,
                Blocks = options.Blocks ? BlockBuilder.Build(tree, scan, udcStatements, directiveStarts) : new List<IdeBlock>(),
                LocalsByEntity = options.Locals ? LocalBuilder.Build(tree, entities, options.Dialect) : new Dictionary<string, List<IdeLocal>>(),
            };
            file.Unsupported = options.Unsupported ? Unsupported(tree, udcStatements) : new List<IdeUnsupported>();
            return file;
        }

        /// <summary>
        /// The parse options of a dialect, built as the old side builds them (XsParserBaseline BaselineModel.FileFor:
        /// XSharpParseOptions.FromVsValues({"dialect:&lt;dialect&gt;"})): the command-line defaults with only the dialect set, so
        /// NoStdDef is off (the standard header XSharpDefs.xh is included), StdDefs is empty, IncludePaths is the default
        /// include folder and there are no defines.
        /// </summary>
        internal static XSharpParseOptions ParseOptionsFor(string dialect)
            => XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { Dialect = DialectOf(dialect) });

        /// <summary>
        /// The parse options of a dialect with the project's option values (<paramref name="vsValues"/>, as XParseOptions.FromVsValues
        /// takes them: "memvar+", "allowdot+", "nostddefs+", "d:A;B", ...). Without values exactly <see cref="ParseOptionsFor(string)"/>.
        /// With values they are mapped as the VS facade maps them (<see cref="XsIdeDocument.MapOptions"/>, as the old side's
        /// FromVsValues does), after a "dialect:" value for <paramref name="dialect"/>, which decides over any "dialect:" value of
        /// the list (the FoxPro corpus files carry their project's MemVars option to every side).
        /// </summary>
        internal static XSharpParseOptions ParseOptionsFor(string dialect, IReadOnlyList<string> vsValues)
        {
            var d = DialectOf(dialect);
            if (vsValues == null || vsValues.Count == 0)
            {
                return ParseOptionsFor(dialect);
            }
            var values = new List<string> { "dialect:" + d };
            values.AddRange(vsValues.Where(v => v != null && !v.StartsWith("dialect:", StringComparison.OrdinalIgnoreCase)));
            return XsIdeDocument.MapOptions(new IdeParseOptions { Dialect = d.ToString(), VsValues = values });
        }

        /// <summary>
        /// The dialect of a dialect name the adapter parses with: <c>Core</c> (also for null or empty), <c>VO</c>, <c>XPP</c>,
        /// <c>Harbour</c>, <c>FoxPro</c>, ignoring case; any other name is an <see cref="ArgumentException"/>.
        /// </summary>
        internal static XSharpDialect DialectOf(string dialect)
        {
            if (string.IsNullOrEmpty(dialect) || string.Equals(dialect, "Core", StringComparison.OrdinalIgnoreCase))
            {
                return XSharpDialect.Core;
            }
            if (string.Equals(dialect, "VO", StringComparison.OrdinalIgnoreCase))
            {
                return XSharpDialect.VO;
            }
            if (string.Equals(dialect, "XPP", StringComparison.OrdinalIgnoreCase))
            {
                return XSharpDialect.XPP;
            }
            if (string.Equals(dialect, "Harbour", StringComparison.OrdinalIgnoreCase))
            {
                return XSharpDialect.Harbour;
            }
            if (string.Equals(dialect, "FoxPro", StringComparison.OrdinalIgnoreCase))
            {
                return XSharpDialect.FoxPro;
            }
            throw new ArgumentException("Unsupported dialect '" + dialect + "' (Core, VO, XPP, Harbour or FoxPro).", nameof(dialect));
        }

        /// <summary>The canonical spelling of a dialect <see cref="ParseOptionsFor(string)"/> accepts (Core, VO, XPP, Harbour, FoxPro); Core for any other name.</summary>
        internal static string CanonicalDialect(string dialect)
        {
            foreach (var name in new[] { "VO", "XPP", "Harbour", "FoxPro" })
            {
                if (string.Equals(dialect, name, StringComparison.OrdinalIgnoreCase))
                {
                    return name;
                }
            }
            return "Core";
        }

        /// <summary>The header layer of the UDC rule set per dialect (Core, VO, XPP, Harbour, FoxPro): the standard header of
        /// <see cref="ParseOptionsFor(string)"/> with an empty path (XsUdcRuleSets, no directives).</summary>
        private static readonly System.Collections.Concurrent.ConcurrentDictionary<string, InternalSyntax.XsUdcRuleSet> s_standardHeaderRules =
            new System.Collections.Concurrent.ConcurrentDictionary<string, InternalSyntax.XsUdcRuleSet>(StringComparer.Ordinal);

        /// <summary>
        /// The header layer of <paramref name="dialect"/>; null when its build fails (lenient, never thrown into the runner's
        /// cause rules). A failure is not cached here (the rule-set cache latches it per key until it is cleared).
        /// </summary>
        private static InternalSyntax.XsUdcRuleSet StandardHeaderRules(string dialect)
        {
            var key = CanonicalDialect(dialect);
            if (s_standardHeaderRules.TryGetValue(key, out var rules))
            {
                return rules;
            }
            try
            {
                rules = InternalSyntax.XsUdcRuleSets.GetOrBuild(ParseOptionsFor(key), "", Array.Empty<InternalSyntax.XsUdcDirective>(), out _, out _);
            }
            catch (Exception e)
            {
                System.Diagnostics.Trace.TraceWarning("XsIdeAdapter: the standard header rules of {0} failed: {1}", key, e.Message);
                return null;
            }
            return s_standardHeaderRules.GetOrAdd(key, rules);
        }

        /// <summary>Tests: forget the header layers of <see cref="StandardHeaderRules"/>.</summary>
        internal static void ClearStandardHeaderRulesForTests() => s_standardHeaderRules.Clear();

        /// <summary>
        /// <paramref name="word"/> is the first match word of a <c>#translate</c>/<c>#xtranslate</c> rule of the standard header of
        /// <paramref name="dialect"/> (Core, VO, XPP, Harbour or FoxPro; Core for any other name), from the header layer of the rule set
        /// (its <c>MayStartTranslate</c> key lookup, then the rule's word as the preprocessor compares it: a <c>#translate</c> word also
        /// by an abbreviation of at least four characters, never a longer word; XsUdcRuleSet.IsTranslateWord). The runner's Q80 rule
        /// XsParser's VS preprocessor marks such a word as a UDC keyword (<c>__DBF</c> of <c>#translate __DBFIELDS__</c>, dbcmd.xh).
        /// </summary>
        internal static bool IsStandardHeaderTranslateWord(string word, string dialect)
            => !string.IsNullOrEmpty(word) && StandardHeaderRules(dialect)?.IsTranslateWord(word) == true;

        /// <summary>
        /// <paramref name="word"/> is the first match word of a <c>#command</c>/<c>#xcommand</c> rule of the standard header of
        /// <paramref name="dialect"/> (<c>MayStartCommand</c>, then the rule's word, as <see cref="IsStandardHeaderTranslateWord"/>). The runner's
        /// Q100 rule: XsParser's VS preprocessor marks such a word as a UDC keyword (<c>ENDSEQUENCE</c> of
        /// <c>#xcommand ENDSEQUENCE</c>, XbasePPCmd.xh).
        /// </summary>
        internal static bool IsStandardHeaderCommandWord(string word, string dialect)
            => !string.IsNullOrEmpty(word) && StandardHeaderRules(dialect)?.IsCommandWord(word) == true;

        /// <summary>
        /// The regions the new parser does not support, in document order: skipped entities (XS9002), skipped
        /// tokens (XS1073) and opaque (UDC shaped) statements that no command rule word accounts for (their
        /// "unknown command" XS9002), named as in unsupported-constructs.json. An opaque statement without that diagnostic is a
        /// supported UDC line (its rule word is known; <see cref="CommandLines"/>). Missing-token marks (XS1003) are not regions:
        /// they are zero width and say nothing about a construct (a VO class without END CLASS is valid VO), nor are the diagnostics of
        /// broken directive lines (<see cref="XsParseDiagnostics.IsDirectiveDiagnostic"/>). Stop is inclusive.
        /// </summary>
        /// <param name="statements">The UDC statements of the tree (the block walk collects them); null: the whole tree is walked.</param>
        internal static List<IdeUnsupported> Unsupported(XsSyntaxTree tree, IEnumerable<UdcStatementSyntax> statements)
            => UnsupportedOf(tree, OpaqueRegions(statements ?? tree.Root.DescendantNodes().OfType<UdcStatementSyntax>()));

        /// <summary>
        /// The regions of <see cref="Unsupported(XsSyntaxTree, IEnumerable{UdcStatementSyntax})"/> from the parse diagnostics of the
        /// whole tree and the regions of the opaque statements in document order (<see cref="OpaqueRegions"/>; the fragment build keeps
        /// those per member fragment).
        /// </summary>
        internal static List<IdeUnsupported> UnsupportedOf(XsSyntaxTree tree, IEnumerable<IdeUnsupported> opaqueRegions)
        {
            var result = new List<IdeUnsupported>();
            foreach (var diagnostic in tree.GetParseDiagnostics())
            {
                if (diagnostic.Code == MissingTokenCode || ConstructNames.IsUnknownCommandDiagnostic(tree, diagnostic))
                {
                    continue;       // an unknown command is reported with its opaque statement
                }
                if (XsParseDiagnostics.IsDirectiveDiagnostic(tree, diagnostic))
                {
                    continue;       // a broken directive line is no construct of the parser
                }
                var span = diagnostic.Location.SourceSpan;
                result.Add(new IdeUnsupported { Construct = ConstructNames.ConstructOf(tree, diagnostic), Start = span.Start, Stop = Math.Max(span.Start, span.End - 1) });
            }
            result.AddRange(opaqueRegions);
            return result.OrderBy(u => u.Start).ThenBy(u => u.Stop).ToList();
        }

        /// <summary>The regions of the opaque statements that no command rule word accounts for (their "unknown command" XS9002).</summary>
        internal static List<IdeUnsupported> OpaqueRegions(IEnumerable<UdcStatementSyntax> statements)
        {
            var result = new List<IdeUnsupported>();
            foreach (var statement in statements)
            {
                if (!ConstructNames.IsUnknownCommand(statement))
                {
                    continue;
                }
                var span = statement.Span;
                result.Add(new IdeUnsupported { Construct = ConstructNames.OpaqueConstructOf(statement), Start = span.Start, Stop = Math.Max(span.Start, span.End - 1) });
            }
            return result;
        }

        /// <summary>
        /// The opaque UDC lines of a parsed tree (the runner's "command lines" table): each UdcStatement with tokens,
        /// with the word that accounts for it (the text at the first mark of the rule set's match, <c>UdcOracle.Ask(...).FirstMarkStart</c>;
        /// the first token for an unknown command, without a rule set and when no rule matches), its 0-based line and whether a rule
        /// accounts for it.
        /// </summary>
        internal static List<IdeCommandLine> CommandLines(XsSyntaxTree tree)
        {
            var result = new List<IdeCommandLine>();
            var oracle = tree.UdcOracle;
            var text = tree.Text;
            foreach (var statement in tree.Root.DescendantNodes().OfType<UdcStatementSyntax>())
            {
                if (statement.Tokens.Count == 0)
                {
                    continue;
                }
                var first = statement.Tokens[0];
                bool known = !ConstructNames.IsUnknownCommand(statement);
                string word = first.Text;
                bool claimed = false;
                if (known && oracle != null)
                {
                    var answer = AskStatement(tree, statement).Value;
                    claimed = answer.Claimed;
                    int mark = answer.FirstMarkStart;
                    if (mark >= 0 && mark != first.SpanStart)
                    {
                        var marked = tree.Root.FindToken(mark);
                        if (marked.SpanStart == mark && marked.Span.Length > 0)
                        {
                            word = marked.Text;
                        }
                    }
                }
                result.Add(new IdeCommandLine
                {
                    Word = word.ToUpperInvariant(),
                    Line = text.Lines.GetLineFromPosition(statement.SpanStart).LineNumber,
                    EndLine = text.Lines.GetLineFromPosition(Math.Max(statement.SpanStart, StatementLineEnd(statement) - 1)).LineNumber,
                    Known = known,
                    Claimed = claimed,
                });
            }
            return result;
        }

        /// <summary>
        /// The tree's UDC oracle asked about <paramref name="statement"/> as the parser asks it (its first token, the end of the last
        /// token in front of its first EOS, the blank end of its first line); null when the tree has no oracle (Compiler mode, rules
        /// pending or failed) or the statement has no tokens. Shared by <see cref="CommandLines"/> and IdeTokenView.UdcAgreement.
        /// </summary>
        internal static InternalSyntax.XsUdcAnswer? AskStatement(XsSyntaxTree tree, UdcStatementSyntax statement)
        {
            var oracle = tree.UdcOracle;
            if (oracle == null || statement.Tokens.Count == 0)
            {
                return null;
            }
            var first = statement.Tokens[0];
            return oracle.Ask(first.SpanStart, StatementLineEnd(statement), BlankEndBefore(tree.Text, first));
        }

        /// <summary>The end of the last token of <paramref name="statement"/> in front of its first EOS (the statement as the parser asks the oracle).</summary>
        private static int StatementLineEnd(UdcStatementSyntax statement)
        {
            int end = statement.Tokens[0].Span.End;
            foreach (var token in statement.Tokens)
            {
                if (token.Kind() == XsSyntaxKind.EOS)
                {
                    break;
                }
                end = token.Span.End;
            }
            return end;
        }

        /// <summary>
        /// The end of the leading trivia piece of <paramref name="first"/> that holds the start of its line (the end of a block comment
        /// that starts above the line), else the line start: the characters the oracle blanks in front of the statement.
        /// </summary>
        private static int BlankEndBefore(SourceText text, LanguageService.CodeAnalysis.SyntaxToken first)
        {
            int lineStart = text.Lines.GetLineFromPosition(first.SpanStart).Start;
            foreach (var trivia in first.LeadingTrivia)
            {
                var span = trivia.FullSpan;
                if (span.Start < lineStart && span.End > lineStart)
                {
                    return span.End;
                }
            }
            return lineStart;
        }

        /// <summary>
        /// The preprocessor's view of <paramref name="text"/> for the differential runner's old-side facts (XSharp.Syntax.Diff
        /// OldFacts, quirk Q20): the spans (start, length) of the DisabledTextTrivia, the code an #if excludes, and the start
        /// of every active token other than EOS and the end of file. The tree is parsed as <see cref="Build(string, string, IdeOptions)"/>
        /// parses it (IDE mode, the parse options of <paramref name="dialect"/>, <paramref name="sourcePath"/> for #include), which
        /// runs the preprocessor as XsParser does. Both lists stay empty when the preprocessor failed. Always today's lexer (the
        /// old side's facts, whatever <see cref="IdeOptions.NativeLexer"/> says).
        /// </summary>
        /// <param name="vsValues">The project's parse option values (<see cref="ParseOptionsFor(string, IReadOnlyList{string})"/>); null: none.</param>
        internal static void PreprocessedText(string text, string dialect, string sourcePath, List<(int Start, int Length)> disabled, List<int> activeStarts,
            IReadOnlyList<string> vsValues = null)
        {
            var tree = XsSyntaxTree.ParseText(SourceText.From(text ?? ""), ParseOptionsFor(dialect, vsValues), XsParseMode.Ide, sourcePath ?? "");
            if (tree.PreprocessorFailed)
            {
                return;
            }
            foreach (var token in tree.Root.DescendantTokens())
            {
                foreach (var trivia in token.LeadingTrivia.Concat(token.TrailingTrivia))
                {
                    if (trivia.Kind() == XsSyntaxKind.DisabledTextTrivia)
                    {
                        disabled.Add((trivia.FullSpan.Start, trivia.FullSpan.Length));
                    }
                }
                var kind = token.Kind();
                if (!token.IsMissing && token.Span.Length > 0 && kind != XsSyntaxKind.EOS && kind != XsSyntaxKind.EndOfFileToken)
                {
                    activeStarts.Add(token.SpanStart);
                }
            }
        }

        /// <summary>
        /// <see cref="Build(string, string, IdeOptions)"/>, also returning the opaque UDC lines of the file (<see cref="CommandLines(XsSyntaxTree)"/>).
        /// </summary>
        public static IdeFile Build(string text, string path, IdeOptions options, out List<IdeCommandLine> commandLines)
        {
            if (options == null)
            {
                throw new ArgumentNullException(nameof(options));
            }
            var tree = ParseTree(text, options);
            var file = Build(tree, options);
            file.Path = path;
            commandLines = CommandLines(tree);
            return file;
        }
    }
}
