//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.Ide;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The lexer-only token view (no old-lexer fallback):<see cref="XsIdeDocument.LexOnly"/> lexes the
    /// whole file with the new lexer and the preprocessor (XsTokenAdapter.LexFile) and runs no parser. Its pieces are the parsed
    /// view's except where the tree decides (<see cref="TreeDecided"/>).
    /// </summary>
    [Collection(nameof(UdcFaultHookCollection))]
    public class LexOnlyViewTests
    {
        /// <summary>The corpus files of <see cref="LexOnly_PiecesEqualParsedView_OnLexicalKinds"/> (every n-th file, deterministic).</summary>
        private const int CorpusSample = 50;

        /// <summary>
        /// The pieces of a parsed view that the tree decides and a lexer cannot (asserted by kind):
        /// <list type="bullet">
        /// <item><c>rshift</c>: the parser joins two GT tokens of a right shift into one RSHIFT token (one piece of length 2); the
        /// lexer has the two GT pieces.</item>
        /// <item><c>omitted</c>: a zero-width token the parser creates (OmittedExpressionToken, e.g. "{ |x|, x }"), which no lexer
        /// token stands for (TreeTokenSource leaves such pieces out as well).</item>
        /// <item><c>textblock</c>: the lines of a TEXT ... ENDTEXT block the parser read as a UdcStatement: their pieces are
        /// TEXT_STRING_CONST (an ENDTEXT behind a line continuation PP_ENDTEXT); the lexer gives the words their own kinds.</item>
        /// </list>
        /// A keyword used as an identifier keeps its lexer kind in the parsed view too, and the plain view marks no UDC word,
        /// so neither is a difference.
        /// </summary>
        private static readonly string[] TreeDecided = { "rshift", "omitted", "textblock" };

        private static IdeParseOptions Options(string dialect, string? path = null, params string[] values) => new IdeParseOptions
        {
            Dialect = dialect,
            VsValues = new[] { "dialect:" + dialect }.Concat(values).ToArray(),
            SourcePath = path,
        };

        private static IdeTokenView Parsed(string text, IdeParseOptions options)
        {
            var result = XsIdeDocument.Parse(text, options).Current;
            Assert.Null(result.File.Crash);
            Assert.NotNull(result.Tokens);
            return result.Tokens;
        }

        /// <summary>The inputs: every IDE fixture and <see cref="CorpusSample"/> repo corpus files, with their parse options.</summary>
        private static IEnumerable<(string Name, string Text, IdeParseOptions Options)> Inputs()
        {
            foreach (var path in Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.prg").OrderBy(p => p, StringComparer.Ordinal))
            {
                yield return (Path.GetFileName(path), File.ReadAllText(path), Options(IdeGoldenTests.DialectOf(path), path));
            }
            var corpus = Corpus.Files().Where(f => Corpus.KnownGapReason(f) == null).ToList();
            int step = Math.Max(1, corpus.Count / CorpusSample);
            for (int i = 0, n = 0; i < corpus.Count && n < CorpusSample; i += step, n++)
            {
                var path = corpus[i];
                yield return (Corpus.ToRelative(path), File.ReadAllText(path), AdapterOutputTests.OptionsFor(path, editor: false));
            }
        }

        /// <summary>
        /// Compares the pieces of one line: the same spans, kinds and roles, except the tree-decided pieces (<see cref="TreeDecided"/>),
        /// which are counted in <paramref name="decided"/>; any other difference goes to <paramref name="failures"/>.
        /// </summary>
        private static void CompareLine(string name, string text, int line, IReadOnlyList<IdeTokenPiece> parsed, IReadOnlyList<IdeTokenPiece> lexed,
            Dictionary<string, int> decided, List<string> failures)
        {
            int i = 0, j = 0;
            while (i < parsed.Count || j < lexed.Count)
            {
                if (i < parsed.Count && parsed[i].Length == 0 && parsed[i].Kind != XSharpLexer.EOS && parsed[i].Kind != IdeTokenView.EndOfFileKind
                    && !(j < lexed.Count && lexed[j].Equals(parsed[i])))
                {
                    Count(decided, "omitted");
                    i++;
                    continue;
                }
                if (i < parsed.Count && parsed[i].Kind == XSharpLexer.RSHIFT && parsed[i].Length == 2 && j + 1 < lexed.Count
                    && IsGt(lexed[j], parsed[i].Start) && IsGt(lexed[j + 1], parsed[i].Start + 1))
                {
                    Count(decided, "rshift");
                    i++;
                    j += 2;
                    continue;
                }
                if (i >= parsed.Count || j >= lexed.Count || parsed[i].Start != lexed[j].Start || parsed[i].Length != lexed[j].Length)
                {
                    failures.Add(Describe(name, text, line, "span", i < parsed.Count ? parsed[i] : default, j < lexed.Count ? lexed[j] : default));
                    return;
                }
                var p = parsed[i];
                var l = lexed[j];
                if (p.Kind != l.Kind || p.Role != l.Role || p.IsUdcKeyword != l.IsUdcKeyword || p.OriginalKind != l.OriginalKind)
                {
                    if (p.Kind == XSharpLexer.TEXT_STRING_CONST || p.Kind == XSharpLexer.PP_ENDTEXT)
                    {
                        Count(decided, "textblock");
                    }
                    else
                    {
                        failures.Add(Describe(name, text, line, "kind", p, l));
                    }
                }
                i++;
                j++;
            }
        }

        private static bool IsGt(IdeTokenPiece piece, int start) => piece.Kind == XSharpLexer.GT && piece.Start == start && piece.Length == 1;

        private static void Count(Dictionary<string, int> counts, string key) => counts[key] = counts.TryGetValue(key, out int n) ? n + 1 : 1;

        private static string Describe(string name, string text, int line, string what, IdeTokenPiece parsed, IdeTokenPiece lexed)
            => name + " line " + (line + 1) + " (" + what + "): parsed " + parsed + " lexed " + lexed + " in '"
                + Line(text, parsed.Length > 0 || parsed.Start > 0 ? parsed.Start : lexed.Start) + "'";

        private static string Line(string text, int position)
        {
            position = Math.Max(0, Math.Min(position, text.Length));
            int start = text.LastIndexOf('\n', Math.Max(0, position - 1)) + 1;
            int end = text.IndexOf('\n', position);
            return text.Substring(start, (end < 0 ? text.Length : end) - start).TrimEnd('\r');
        }

        [Fact]
        public void LexOnly_PiecesEqualParsedView_OnLexicalKinds()
        {
            var decided = new Dictionary<string, int>();
            var failures = new List<string>();
            int files = 0, lines = 0;
            foreach (var (name, text, options) in Inputs())
            {
                files++;
                var parsed = Parsed(text, options);
                var lexed = XsIdeDocument.LexOnly(text, options);
                Assert.Equal(parsed.LineCount, lexed.LineCount);
                for (int line = 0; line < parsed.LineCount; line++)
                {
                    lines++;
                    CompareLine(name, text, line, parsed.PiecesOnLine(line, false), lexed.PiecesOnLine(line, false), decided, failures);
                }
            }
            Assert.True(files > CorpusSample, "too few inputs: " + files);
            Assert.True(failures.Count == 0, failures.Count + " differences outside the tree-decided list, first:\n" + string.Join("\n", failures.Take(20)));
            Assert.All(decided.Keys, k => Assert.Contains(k, TreeDecided));
            // the comparison sees the tree-decided pieces (the fixtures have text blocks and right shifts)
            Assert.True(decided.ContainsKey("textblock"), "no text block line compared (" + lines + " lines)");
        }

        [Fact]
        public void LexOnly_ExcludedCode_IsExcluded()
        {
            const string text = "#ifdef FOO\r\nFUNCTION Foo() AS INT\r\n   RETURN 1 // one\r\n#endif\r\nFUNCTION Bar() AS INT\r\n   RETURN 2\r\n";
            var view = XsIdeDocument.LexOnly(text, Options("Core"));
            Assert.True(IsNonCodeLine(view, 0));
            Assert.True(IsNonCodeLine(view, 1));
            Assert.True(IsNonCodeLine(view, 2));
            Assert.Contains(view.PiecesOnLine(1, false), p => p.Role == IdeTokenRole.Excluded && text.Substring(p.Start, p.Length) == "FUNCTION");
            Assert.False(IsNonCodeLine(view, 4));
            Assert.False(IsNonCodeLine(view, 5));

            // FOO defined: the branch is code
            var defined = XsIdeDocument.LexOnly(text, Options("Core", null, "d:FOO"));
            Assert.False(IsNonCodeLine(defined, 1));
            Assert.DoesNotContain(defined.PiecesOnLine(1, false), p => p.Role == IdeTokenRole.Excluded);
        }

        /// <summary>TreeTokenSource.IsNonCodeLine on the view: no code piece other than an end of statement, of file or text.</summary>
        private static bool IsNonCodeLine(IdeTokenView view, int line)
            => view.PiecesOnLine(line, false).All(p => p.Role != IdeTokenRole.Code || p.Kind == XSharpLexer.EOS || p.Kind == IdeTokenView.EndOfFileKind
                || p.Kind == XSharpLexer.TEXT_STRING_CONST);

        /// <summary>
        /// No parser runs. The view's tree holds the lexer's tokens in token containers only (no member, statement or
        /// expression node) and reports no parse diagnostic, also for text the parser reads as members with errors.
        /// </summary>
        [Fact]
        public void LexOnly_RunsNoParser()
        {
            var text = "CLASS C\r\n   METHOD M() AS INT\r\n      IF x > 1 .AND. (y\r\n         RETURN ((((1\r\n      ENDIF\r\nEND CLASS\r\n"
                + "FUNCTION F() AS VOID\r\n   LOCAL a := { |x|, x } AS ARRAY\r\n   ? a[1][2] >> 3\r\n";
            var view = XsIdeDocument.LexOnly(text, Options("Core"));
            var root = view.Tree.Root;
            Assert.Equal(text, root.ToFullString());
            var kinds = root.DescendantNodes().Select(n => (XsSyntaxKind)n.RawKind).Distinct().ToList();
            Assert.All(kinds, k => Assert.True(k == XsSyntaxKind.SkippedEntity, "a parser node in the lexer-only tree: " + k));
            Assert.NotEmpty(kinds);
            Assert.Empty(view.Tree.GetParseDiagnostics());
            Assert.True(view.Tree.IsLexOnly);
            // its token containers are no entities: never reparsed incrementally
            Assert.Throws<InvalidOperationException>(() => view.Tree.ParseIncremental(view.Tree.Text));
            // the parsed view of the same text has members and statements
            Assert.Contains(Parsed(text, Options("Core")).Tree.Root.DescendantNodes(), n => n.RawKind == (int)XsSyntaxKind.IfStatement);
        }

        [Fact]
        public void LexOnly_EmptyText_GivesView()
        {
            var view = XsIdeDocument.LexOnly("", Options("Core"));
            Assert.Equal(1, view.LineCount);
            Assert.Equal(Parsed("", Options("Core")).PiecesOnLine(0, false), view.PiecesOnLine(0, false));
            Assert.NotNull(XsIdeDocument.LexOnly(null, Options("Core")));
            Assert.Throws<ArgumentNullException>(() => XsIdeDocument.LexOnly("x", null));
        }

        /// <summary>The one-line lex (TreeTokenSource.LexText) is the parsed view's: the same lexer options, with and without UDC rules.</summary>
        [Fact]
        public void LexOnly_LexLine_SameAsParsedView()
        {
            const string text = "#command FOO <x> TO <y> => <y> := <x>\r\nFUNCTION F() AS VOID\r\n   LOCAL a AS INT\r\n   FOO 1 TO a\r\n   RETURN\r\n";
            string[] lines = { "   FOO 2 TO a", "   LOCAL b := a >> 1 // shift", "ENDDEFINE", "   x := \"text\" + 'c' + [s]", "   a := 1 ; b := 2", "   && note" };
            foreach (var dialect in new[] { "Core", "VO", "FoxPro" })
            {
                var options = Options(dialect);
                var parsedResult = XsIdeDocument.Parse(text, options).Current;
                var parsed = parsedResult.Tokens;
                var lexed = XsIdeDocument.LexOnly(text, options);
                var rules = UdcDocumentRules.Of(parsedResult);
                rules.EnsureBuilt();
                foreach (var line in lines)
                {
                    Assert.Equal(parsed.LexLine(line, 100), lexed.LexLine(line, 100));
                    Assert.Equal(parsed.LexLine(line, 100, 3, rules), lexed.LexLine(line, 100, 3, rules));
                }
                Assert.Contains(lexed.LexLine(lines[0], 100, 3, rules), p => p.IsUdcKeyword);
            }
        }

        /// <summary>TreeTokenSource wraps a view WithUdcRules when the rules are built: the lexer-only view marks the UDC words as the parsed view does.</summary>
        [Fact]
        public void LexOnly_WithUdcRules_SameMarkingAsParsedView()
        {
            const string text = "#command FOO <x> TO <y> => <y> := <x>\r\nFUNCTION F(x)\r\n   LOCAL a AS INT\r\n   FOO 1 TO a\r\n   DEFAULT x TO 1\r\n   RETURN x\r\n";
            var options = Options("VO");
            var parsed = Parsed(text, options);
            var lexed = XsIdeDocument.LexOnly(text, options);
            var rules = UdcDocumentRules.Of(lexed);
            rules.EnsureBuilt();
            var parsedRules = UdcDocumentRules.Of(parsed);
            parsedRules.EnsureBuilt();
            var lexedMatcher = lexed.WithUdcRules(rules, e => throw new InvalidOperationException("no fallback expected", e));
            var parsedMatcher = parsed.WithUdcRules(parsedRules, e => throw new InvalidOperationException("no fallback expected", e));
            for (int line = 0; line < parsed.LineCount; line++)
            {
                Assert.Equal(parsedMatcher.PiecesOnLine(line, false), lexedMatcher.PiecesOnLine(line, false));
            }
            Assert.Contains(lexedMatcher.PiecesOnLine(3, false), p => p.IsUdcKeyword && text.Substring(p.Start, p.Length) == "FOO");
            Assert.Contains(lexedMatcher.PiecesOnLine(4, false), p => p.IsUdcKeyword && text.Substring(p.Start, p.Length) == "DEFAULT");
            Assert.NotNull(lexedMatcher.UdcRuleAt(text.IndexOf("FOO 1", StringComparison.Ordinal)));
        }
    }
}
