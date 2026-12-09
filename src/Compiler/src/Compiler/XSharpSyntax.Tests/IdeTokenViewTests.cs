//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.Bench;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The read-only token view over the new tree. Where the old lexer
    /// defines the expectation, it is derived from the old lexer: <see cref="OldPieces"/> lexes with XSharpLexer and the full
    /// preprocessor marking excluded code (XsTokenAdapter.LexFileTokens), and maps channel and type to a role by the table of
    /// LexerTokenSource. The two changes only the VSParser build of the preprocessor makes (UDC_KEYWORD on UDC words,
    /// TEXT_STRING_CONST on the lines of a TEXT block) are not reachable from this project; those tests state their expected
    /// pieces literally.
    /// </summary>
    [Collection(nameof(UdcFaultHookCollection))]
    public class IdeTokenViewTests
    {
        /// <summary>Edits per keystroke chain.</summary>
        private const int ChainEdits = 300;

        private static IdeParseOptions Options(string dialect) => new IdeParseOptions
        {
            Dialect = dialect,
            VsValues = new[] { "dialect:" + dialect },
        };

        private static IdeTokenView View(string text, string dialect = "Core")
        {
            var result = XsIdeDocument.Parse(text, Options(dialect)).Current;
            Assert.Null(result.File.Crash);
            Assert.NotNull(result.Tokens);
            return result.Tokens;
        }

        /// <summary>
        /// A view over a tree whose UDC rule set is not built: an Ide parse builds the rule set itself, so the
        /// rules-not-built tests parse taking cached rule sets only (C3); the text must have a directive no other test has.
        /// </summary>
        private static IdeTokenView PendingView(string text, string dialect = "Core")
        {
            var tree = XsSyntaxTree.ParseText(LanguageService.CodeAnalysis.Text.SourceText.From(text), XsIdeDocument.MapOptions(Options(dialect)), XsParseMode.Ide, "",
                skipBodies: false, XsUdcRulesMode.CachedOnly);
            Assert.True(tree.UdcRulesPending);
            return new IdeTokenView(tree);
        }

        private static (string Text, int Kind, IdeTokenRole Role) P(string text, int kind, IdeTokenRole role) => (text, kind, role);

        private static void AssertLine(string source, IdeTokenView view, int line, params (string Text, int Kind, IdeTokenRole Role)[] expected)
        {
            var pieces = view.PiecesOnLine(line, false);
            var actual = pieces.Select(p => (source.Substring(p.Start, p.Length), p.Kind, p.Role)).ToArray();
            Assert.True(expected.SequenceEqual(actual), "line " + line + ":\n expected " + Show(expected) + "\n actual   " + Show(actual));
        }

        private static string Show(IEnumerable<(string Text, int Kind, IdeTokenRole Role)> pieces)
            => string.Join(" ", pieces.Select(p => "[" + p.Text.Replace("\r", "\\r").Replace("\n", "\\n") + "|" + KindName(p.Kind) + "|" + p.Role + "]"));

        private static string KindName(int kind) => ((XsSyntaxKind)kind).ToString();

        /// <summary>The role LexerTokenSource gives an old lexer token (a copy of its table).</summary>
        private static IdeTokenRole OldRole(int channel, int type, string text)
        {
            switch (channel)
            {
                case XSharpLexer.PREPROCESSORCHANNEL:
                    return IdeTokenRole.Preprocessor;
                case XSharpLexer.DEFOUTCHANNEL:
                    return IdeTokenRole.Excluded;
                case XSharpLexer.XMLDOCCHANNEL:
                    return IdeTokenRole.DocComment;
            }
            switch (type)
            {
                case XSharpLexer.LINE_CONT:
                case XSharpLexer.LINE_CONT_OLD:
                    return IdeTokenRole.LineContinuation;
                case XSharpLexer.WS:
                case XSharpLexer.NL:
                    return text.Length > 0 && text.All(c => c == '\r' || c == '\n') ? IdeTokenRole.EndOfLine : IdeTokenRole.Whitespace;
            }
            if (channel == XSharpLexer.Hidden)
            {
                return XSharpLexer.IsComment(type) ? IdeTokenRole.Comment : IdeTokenRole.Whitespace;
            }
            return IdeTokenRole.Code;
        }

        /// <summary>The pieces the old path has for <paramref name="text"/> (see the class comment), without the end of file.</summary>
        private static List<(int Start, int Length, IdeTokenRole Role, int Kind)> OldPieces(string text, string dialect)
        {
            var options = XsIdeDocument.MapOptions(Options(dialect));
            var tokens = XsTokenAdapter.LexFileTokens(text, options, "", false, out _, out _);
            var result = new List<(int Start, int Length, IdeTokenRole Role, int Kind)>();
            foreach (var t in tokens)
            {
                if (t.Type < 0)
                {
                    continue;
                }
                var tokenText = text.Substring(t.StartIndex, Math.Max(0, t.StopIndex - t.StartIndex + 1));
                result.Add((t.StartIndex, tokenText.Length, OldRole(t.Channel, t.Type, tokenText), t.Type));
            }
            return result;
        }

        /// <summary>
        /// Every character lies in a piece with the start, length, role and kind of the old lexer's token there (excluded code
        /// included: it is re-lexed). Positions in <paramref name="tolerated"/> are skipped (each test says why).
        /// </summary>
        private static void AssertMatchesOld(string text, string dialect, IdeTokenView view, params int[] tolerated)
        {
            var old = OldPieces(text, dialect);
            var failures = new List<string>();
            int o = 0;
            for (int c = 0; c < text.Length; c++)
            {
                while (o < old.Count && (old[o].Length == 0 || old[o].Start + old[o].Length <= c))
                {
                    o++;
                }
                Assert.True(o < old.Count && old[o].Start <= c, "the old lexer has no token at " + c);
                var piece = view.PieceAt(c);
                Assert.True(piece.Start <= c && c < piece.End, "no piece covers " + c + " (PieceAt gave " + piece + ")");
                if (Array.IndexOf(tolerated, c) >= 0)
                {
                    continue;
                }
                var expected = old[o];
                if (piece.Role != expected.Role || piece.Kind != expected.Kind || piece.Start != expected.Start || piece.Length != expected.Length)
                {
                    failures.Add("offset " + c + " '" + Esc(text[c].ToString()) + "': old " + expected.Start + "+" + expected.Length + " " + expected.Role + "/" + KindName(expected.Kind)
                        + ", view " + piece.Start + "+" + piece.Length + " " + piece.Role + "/" + KindName(piece.Kind));
                }
            }
            Assert.True(failures.Count == 0, failures.Count + " characters differ:\n" + string.Join("\n", failures.Take(20)));
        }

        private static string Esc(string s) => s.Replace("\r", "\\r").Replace("\n", "\\n");

        /// <summary>The pieces of every line are in order and cover the line (line break included) without gaps or overlaps.</summary>
        private static void AssertCoversLines(string text, IdeTokenView view)
        {
            var starts = LineStarts(text);
            Assert.Equal(starts.Count, view.LineCount);
            for (int line = 0; line < starts.Count; line++)
            {
                int lineStart = starts[line];
                int lineEnd = line + 1 < starts.Count ? starts[line + 1] : text.Length;
                var pieces = view.PiecesOnLine(line, false);
                if (lineEnd == lineStart)
                {
                    Assert.All(pieces, p => Assert.Equal(0, p.Length));
                    continue;
                }
                Assert.NotEmpty(pieces);
                Assert.True(pieces[0].Start <= lineStart, "line " + line + " starts after its first piece");
                Assert.True(pieces[pieces.Count - 1].End >= lineEnd, "line " + line + " ends after its last piece");
                for (int i = 1; i < pieces.Count; i++)
                {
                    Assert.True(pieces[i - 1].End == pieces[i].Start, "gap or overlap on line " + line + " between " + pieces[i - 1] + " and " + pieces[i]);
                }
            }
        }

        private static List<int> LineStarts(string text)
        {
            var starts = new List<int> { 0 };
            for (int i = 0; i < text.Length; i++)
            {
                if (text[i] == '\r' && i + 1 < text.Length && text[i + 1] == '\n')
                {
                    i++;
                }
                if (text[i] == '\r' || text[i] == '\n')
                {
                    starts.Add(i + 1);
                }
            }
            return starts;
        }

        /// <summary>All pieces in text order, each once (a multi-line piece only on its first line).</summary>
        private static List<IdeTokenPiece> AllPieces(IdeTokenView view)
        {
            var result = new List<IdeTokenPiece>();
            for (int line = 0; line < view.LineCount; line++)
            {
                foreach (var piece in view.PiecesOnLine(line, false))
                {
                    if (result.Count > 0 && result[result.Count - 1].Equals(piece))
                    {
                        continue;
                    }
                    result.Add(piece);
                }
            }
            return result;
        }

        // ---- fixtures --------------------------------------------------------------------------------------

        [Fact]
        public void CodeLine_KindsAreLexerTypes_PiecesCoverTheLine()
        {
            const string text = "FUNCTION F() AS INT\r\n    LOCAL x := 1 + 2 AS INT // c\r\n    RETURN x\r\n";
            var view = View(text);
            AssertLine(text, view, 1,
                P("    ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("LOCAL", XSharpLexer.LOCAL, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("x", XSharpLexer.ID, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P(":=", XSharpLexer.ASSIGN_OP, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("1", XSharpLexer.INT_CONST, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("+", XSharpLexer.PLUS, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("2", XSharpLexer.INT_CONST, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("AS", XSharpLexer.AS, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("INT", XSharpLexer.INT, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("// c", XSharpLexer.SL_COMMENT, IdeTokenRole.Comment),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            Assert.All(view.PiecesOnLine(1, false), p => Assert.False(p.IsUdcKeyword));
            Assert.Equal(4, view.LineCount);
            // the empty last line holds the end of file only (the old lexer's EOF token)
            Assert.Equal(new[] { new IdeTokenPiece(IdeTokenView.EndOfFileKind, text.Length, 0, IdeTokenRole.Code, false) }, view.PiecesOnLine(3, false));
            Assert.Empty(view.PiecesOnLine(4, false));
            Assert.Empty(view.PiecesOnLine(-1, false));
            AssertCoversLines(text, view);
            AssertMatchesOld(text, "Core", view);
        }

        /// <summary>
        /// Color seam: an empty first argument is a node without tokens; the walk must continue with the node's next slot
        /// instead of skipping the whole node (the tokens after the empty argument were lost).
        /// </summary>
        [Fact]
        public void EmptyArgument_TokensAfterItArePieces()
        {
            const string text = "FUNCTION F() AS VOID\r\n    DbUseArea(,\"DBFCDX\",y,,FALSE)\r\n    RETURN\r\n";
            var view = View(text);
            AssertCoversLines(text, view);
            AssertMatchesOld(text, "Core", view);
        }

        [Fact]
        public void Continuation_WithContinuationJoinsTheNextLine()
        {
            const string text = "FUNCTION F() AS INT\r\n    LOCAL x := 1 + ;\r\n      2 // c\r\n    RETURN x\r\n";
            var view = View(text);
            AssertLine(text, view, 1,
                P("    ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("LOCAL", XSharpLexer.LOCAL, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("x", XSharpLexer.ID, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P(":=", XSharpLexer.ASSIGN_OP, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("1", XSharpLexer.INT_CONST, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("+", XSharpLexer.PLUS, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P(";", XSharpLexer.LINE_CONT, IdeTokenRole.LineContinuation),
                P("\r\n", XSharpLexer.WS, IdeTokenRole.EndOfLine));     // the old lexer: the line break of a continuation is WS
            var line1 = view.PiecesOnLine(1, false);
            var line2 = view.PiecesOnLine(2, false);
            var joined = view.PiecesOnLine(1, true);
            Assert.Equal(line1.Concat(line2), joined);
            Assert.Equal(XSharpLexer.EOS, joined[joined.Count - 1].Kind);
            Assert.Equal(line2, view.PiecesOnLine(2, true));       // line 2 does not continue
            Assert.Equal(view.PiecesOnLine(0, false), view.PiecesOnLine(0, true));
            AssertCoversLines(text, view);
            AssertMatchesOld(text, "Core", view);
        }

        [Fact]
        public void DefineWithTrailingComment_PreprocessorPiecesAndCommentPiece()
        {
            const string text = "#define X 1 // c\r\nFUNCTION F() AS INT\r\n RETURN X\r\n";
            var view = View(text);
            AssertLine(text, view, 0,
                P("#define", XSharpLexer.PP_DEFINE, IdeTokenRole.Preprocessor),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("X", XSharpLexer.ID, IdeTokenRole.Preprocessor),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("1", XSharpLexer.INT_CONST, IdeTokenRole.Preprocessor),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("// c", XSharpLexer.SL_COMMENT, IdeTokenRole.Comment),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Preprocessor));
            AssertCoversLines(text, view);
            AssertMatchesOld(text, "Core", view);
        }

        /// <summary>Excluded text is re-lexed; its pieces are the old lexer's tokens on the DEFOUT channel (Excluded).</summary>
        [Fact]
        public void IfdefExcludedBlock_PiecesAreTheExcludedTokens()
        {
            const string text = "#ifdef FOO\r\n    x := 1 // c\r\n  \r\n\r\n  y := 2\r\n#endif // e\r\nFUNCTION F() AS VOID\r\n RETURN\r\n";
            var view = View(text);
            AssertLine(text, view, 1,
                P("    ", XSharpLexer.WS, IdeTokenRole.Excluded),
                P("x", XSharpLexer.ID, IdeTokenRole.Excluded),
                P(" ", XSharpLexer.WS, IdeTokenRole.Excluded),
                P(":=", XSharpLexer.ASSIGN_OP, IdeTokenRole.Excluded),
                P(" ", XSharpLexer.WS, IdeTokenRole.Excluded),
                P("1", XSharpLexer.INT_CONST, IdeTokenRole.Excluded),
                P(" ", XSharpLexer.WS, IdeTokenRole.Excluded),
                P("// c", XSharpLexer.SL_COMMENT, IdeTokenRole.Excluded),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            AssertLine(text, view, 2,
                P("  ", XSharpLexer.WS, IdeTokenRole.Excluded),
                P("\r\n", XSharpLexer.NL, IdeTokenRole.EndOfLine));
            AssertLine(text, view, 3,
                P("\r\n", XSharpLexer.NL, IdeTokenRole.EndOfLine));
            AssertLine(text, view, 5,
                P("#endif", XSharpLexer.PP_ENDIF, IdeTokenRole.Preprocessor),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("// e", XSharpLexer.SL_COMMENT, IdeTokenRole.Comment),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Preprocessor));
            AssertCoversLines(text, view);
            AssertMatchesOld(text, "Core", view);
        }

        /// <summary>
        /// A `;` statement separator in the middle of an excluded line is an EOS the preprocessor puts on the DEFOUT channel
        /// (Excluded); only the EOS that ends the line stays on the default channel (Code).
        /// </summary>
        [Fact]
        public void IfdefExcludedBlock_MidLineSeparatorStaysExcluded()
        {
            const string text = "#ifdef NOT_DEFINED_X\r\n a := 1 ; a := 2\r\n METHOD M() AS VOID ; SUPER:M()\r\n#endif\r\nFUNCTION F() AS VOID\r\n RETURN\r\n";
            var view = View(text);
            AssertLine(text, view, 1,
                P(" ", XSharpLexer.WS, IdeTokenRole.Excluded),
                P("a", XSharpLexer.ID, IdeTokenRole.Excluded),
                P(" ", XSharpLexer.WS, IdeTokenRole.Excluded),
                P(":=", XSharpLexer.ASSIGN_OP, IdeTokenRole.Excluded),
                P(" ", XSharpLexer.WS, IdeTokenRole.Excluded),
                P("1", XSharpLexer.INT_CONST, IdeTokenRole.Excluded),
                P(" ", XSharpLexer.WS, IdeTokenRole.Excluded),
                P(";", XSharpLexer.EOS, IdeTokenRole.Excluded),
                P(" ", XSharpLexer.WS, IdeTokenRole.Excluded),
                P("a", XSharpLexer.ID, IdeTokenRole.Excluded),
                P(" ", XSharpLexer.WS, IdeTokenRole.Excluded),
                P(":=", XSharpLexer.ASSIGN_OP, IdeTokenRole.Excluded),
                P(" ", XSharpLexer.WS, IdeTokenRole.Excluded),
                P("2", XSharpLexer.INT_CONST, IdeTokenRole.Excluded),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            AssertMatchesOld(text, "Core", view);
        }

        [Fact]
        public void DocComment_DocCommentPiece()
        {
            const string text = "/// <summary>doc</summary>\r\nFUNCTION F() AS VOID\r\n RETURN\r\n";
            var view = View(text);
            AssertLine(text, view, 0,
                P("/// <summary>doc</summary>", XSharpLexer.DOC_COMMENT, IdeTokenRole.DocComment),
                P("\r\n", XSharpLexer.NL, IdeTokenRole.EndOfLine));
            AssertCoversLines(text, view);
            AssertMatchesOld(text, "Core", view);
        }

        /// <summary>
        /// The VSParser preprocessor gives every token of a text line (hidden ones included, XSharpPreprocessor ReadLine and
        /// doTextLine) the type TEXT_STRING_CONST and keeps its channel, and gives the matched words of TEXT and ENDTEXT the type
        /// UDC_KEYWORD (literal expectations, see the class comment; on the matcher view, the plain view marks no UDC word).
        /// LexerTokenSource makes a hidden TEXT_STRING_CONST Whitespace, so a "//" or "/* */" in a text line is no comment. The EOS
        /// of a line stays as it is.
        /// </summary>
        [Fact]
        public void TextBlock_LinesAreTextStrings()
        {
            const string text = "FUNCTION F() AS VOID\r\n TEXT\r\n hello world\r\n  more 1\r\n ENDTEXT\r\n RETURN\r\n";
            var plain = View(text, "VO");
            for (int l = 0; l < plain.LineCount; l++)
            {
                Assert.DoesNotContain(plain.PiecesOnLine(l, false), p => p.IsUdcKeyword);
            }
            Assert.Equal(XSharpLexer.TEXT_STRING_CONST, plain.PiecesOnLine(2, false)[1].Kind);
            var view = Matcher(plain);
            AssertLine(text, view, 1,
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("TEXT", XSharpLexer.UDC_KEYWORD, IdeTokenRole.Code),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            AssertLine(text, view, 2,
                P(" ", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P("hello", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Code),
                P(" ", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P("world", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Code),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            AssertLine(text, view, 3,
                P("  ", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P("more", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Code),
                P(" ", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P("1", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Code),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            AssertLine(text, view, 4,
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("ENDTEXT", XSharpLexer.UDC_KEYWORD, IdeTokenRole.Code),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            AssertLine(text, view, 5,
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("RETURN", XSharpLexer.RETURN, IdeTokenRole.Code),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            Assert.True(view.PiecesOnLine(1, false)[1].IsUdcKeyword);
            Assert.True(view.PiecesOnLine(4, false)[1].IsUdcKeyword);
            Assert.False(view.PiecesOnLine(2, false)[1].IsUdcKeyword);
            AssertCoversLines(text, view);
        }

        /// <summary>Comments in a text line are text: TEXT_STRING_CONST on their channel, so Whitespace.</summary>
        [Fact]
        public void TextBlock_CommentsInATextLineAreText()
        {
            const string text = "FUNCTION F() AS VOID\r\n TEXT\r\n a // b\r\n c /* d */ e\r\n ENDTEXT\r\n RETURN\r\n";
            var view = Matcher(View(text, "VO"));
            AssertLine(text, view, 2,
                P(" ", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P("a", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Code),
                P(" ", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P("// b", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            AssertLine(text, view, 3,
                P(" ", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P("c", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Code),
                P(" ", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P("/* d */", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P(" ", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P("e", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Code),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            // the ENDTEXT line is a normal line again
            AssertLine(text, view, 4,
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("ENDTEXT", XSharpLexer.UDC_KEYWORD, IdeTokenRole.Code),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            AssertCoversLines(text, view);
        }

        private const string TextHead = "FUNCTION Start() AS VOID\r\nLOCAL cVar AS STRING\r\nTEXT TO cVar\r\n";

        /// <summary>
        /// Color seam (C947/R934): a line continuation in a text line and the line break behind it are hidden tokens of the
        /// text line, so the VSParser preprocessor retypes them to TEXT_STRING_CONST (Whitespace; no IsContinued flag on the next
        /// line). Expected pieces as "XsParserBaseline colorseam ... pieces" shows them for the old path.
        /// </summary>
        [Fact]
        public void TextBlock_LineContinuationInATextLineIsText()
        {
            const string text = TextHead + "a; // x\r\nb\r\n\r\nENDTEXT\r\n? cVar\r\nRETURN\r\n";
            var view = Matcher(View(text));
            AssertLine(text, view, 3,
                P("a", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Code),
                P(";", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P(" ", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P("// x", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P("\r\n", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace));
            AssertLine(text, view, 4,
                P("b", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Code),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            AssertLine(text, view, 6,
                P("ENDTEXT", XSharpLexer.UDC_KEYWORD, IdeTokenRole.Code),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            AssertCoversLines(text, view);
        }

        /// <summary>
        /// Color seam (C947/R934): an ENDTEXT behind a line continuation ends the text block in the middle of the joined line
        /// (XSharpPreprocessor splits the line there): the ENDTEXT is PP_ENDTEXT on the default channel, the token right before it
        /// and the tokens behind it keep their own type, every token before that is text.
        /// </summary>
        [Fact]
        public void TextBlock_EndTextBehindAContinuation()
        {
            const string text = TextHead + "some text;\r\nother text;\r\nENDTEXT\r\n? cVar\r\nRETURN\r\n";
            var view = View(text);
            AssertLine(text, view, 3,
                P("some", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Code),
                P(" ", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P("text", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Code),
                P(";", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P("\r\n", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace));
            AssertLine(text, view, 4,
                P("other", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Code),
                P(" ", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P("text", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Code),
                P(";", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P("\r\n", XSharpLexer.WS, IdeTokenRole.EndOfLine));       // the token before ENDTEXT is not text
            AssertLine(text, view, 5,
                P("ENDTEXT", XSharpLexer.PP_ENDTEXT, IdeTokenRole.Code),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            AssertLine(text, view, 6,
                P("?", XSharpLexer.QMARK, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("cVar", XSharpLexer.ID, IdeTokenRole.Code),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            AssertCoversLines(text, view);
        }

        /// <summary>As <see cref="TextBlock_EndTextBehindAContinuation"/> with an indented ENDTEXT and a comment behind it.</summary>
        [Fact]
        public void TextBlock_IndentedEndTextBehindAContinuation()
        {
            const string text = TextHead + "some text;\r\n   ENDTEXT // c\r\n? cVar\r\nRETURN\r\n";
            var view = View(text);
            AssertLine(text, view, 3,
                P("some", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Code),
                P(" ", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P("text", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Code),
                P(";", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P("\r\n", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace));
            AssertLine(text, view, 4,
                P("   ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("ENDTEXT", XSharpLexer.PP_ENDTEXT, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("// c", XSharpLexer.SL_COMMENT, IdeTokenRole.Comment),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            AssertCoversLines(text, view);
        }

        /// <summary>
        /// The preprocessor's rule is wider than the parser's: an ENDTEXT anywhere behind the continuation ("b ENDTEXT") ends the text
        /// there too. The view follows the preprocessor on that line (the parser's block runs on to the next ENDTEXT line, which is a
        /// UDC keyword either way).
        /// </summary>
        [Fact]
        public void TextBlock_EndTextLaterOnAContinuedLine()
        {
            const string text = TextHead + "a;\r\nb ENDTEXT\r\nENDTEXT\r\n? cVar\r\nRETURN\r\n";
            var view = Matcher(View(text));
            AssertLine(text, view, 3,
                P("a", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Code),
                P(";", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace),
                P("\r\n", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Whitespace));
            AssertLine(text, view, 4,
                P("b", XSharpLexer.TEXT_STRING_CONST, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("ENDTEXT", XSharpLexer.PP_ENDTEXT, IdeTokenRole.Code),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            AssertLine(text, view, 5,
                P("ENDTEXT", XSharpLexer.UDC_KEYWORD, IdeTokenRole.Code),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            AssertCoversLines(text, view);
        }

        /// <summary>The tree keeps "][" (and "] /* c */ [") of an x][y dimension list as one RBRKT token; the view splits it.</summary>
        [Fact]
        public void BracketPair_IsSplitIntoBracketsAndTrivia()
        {
            const string text = "FUNCTION F() AS VOID\r\n LOCAL a[1][2]\r\n LOCAL b[1] /* c */ [2]\r\n RETURN\r\n";
            var view = View(text);
            AssertLine(text, view, 1,
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("LOCAL", XSharpLexer.LOCAL, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("a", XSharpLexer.ID, IdeTokenRole.Code),
                P("[", XSharpLexer.LBRKT, IdeTokenRole.Code),
                P("1", XSharpLexer.INT_CONST, IdeTokenRole.Code),
                P("]", XSharpLexer.RBRKT, IdeTokenRole.Code),
                P("[", XSharpLexer.LBRKT, IdeTokenRole.Code),
                P("2", XSharpLexer.INT_CONST, IdeTokenRole.Code),
                P("]", XSharpLexer.RBRKT, IdeTokenRole.Code),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            AssertLine(text, view, 2,
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("LOCAL", XSharpLexer.LOCAL, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("b", XSharpLexer.ID, IdeTokenRole.Code),
                P("[", XSharpLexer.LBRKT, IdeTokenRole.Code),
                P("1", XSharpLexer.INT_CONST, IdeTokenRole.Code),
                P("]", XSharpLexer.RBRKT, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("/* c */", XSharpLexer.ML_COMMENT, IdeTokenRole.Comment),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("[", XSharpLexer.LBRKT, IdeTokenRole.Code),
                P("2", XSharpLexer.INT_CONST, IdeTokenRole.Code),
                P("]", XSharpLexer.RBRKT, IdeTokenRole.Code),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            AssertCoversLines(text, view);
            AssertMatchesOld(text, "Core", view);
        }

        /// <summary>The view with the UDC marking of its document's rules (built here; no fallback expected).</summary>
        private static IdeTokenView Matcher(IdeTokenView view)
        {
            var rules = UdcDocumentRules.Of(view);
            rules.EnsureBuilt();
            return view.WithUdcRules(rules, e => throw new InvalidOperationException("no fallback expected", e));
        }

        /// <summary>
        /// The plain view marks no UDC keyword, neither a stray ENDIF (a UdcStatement no rule claims) nor
        /// DEFAULT x TO 1 (the header's #xcommand, VO); the matcher view marks what the rules match (DEFAULT and TO, not ENDIF).
        /// </summary>
        [Fact]
        public void PlainView_MarksNoUdc()
        {
            const string text = "FUNCTION F(x)\r\n ENDIF\r\n DEFAULT x TO 1\r\n RETURN x\r\n";
            var view = View(text, "VO");
            for (int l = 0; l < view.LineCount; l++)
            {
                Assert.DoesNotContain(view.PiecesOnLine(l, false), p => p.IsUdcKeyword || p.Kind == XSharpLexer.UDC_KEYWORD);
            }
            var first = view.PiecesOnLine(2, false).Single(p => text.Substring(p.Start, p.Length) == "DEFAULT");
            Assert.Equal((LexerKind("DEFAULT", "VO"), IdeTokenRole.Code), (first.Kind, first.Role));
            Assert.DoesNotContain(view.LexLine("DEFAULT y TO 2", 0), p => p.IsUdcKeyword);
            Assert.DoesNotContain(view.LexLine("ENDIF", 0, 2, null), p => p.IsUdcKeyword);
            AssertCoversLines(text, view);
            // apart from the UDC word (the old lexer's UDC_KEYWORD), the old lexer's pieces
            AssertMatchesOld(text, "VO", view, Enumerable.Range(first.Start, first.Length).ToArray());

            var matcher = Matcher(view);
            Assert.Empty(UdcPieces(text, matcher, 1));
            Assert.Equal(new[] { ("DEFAULT", XSharpLexer.UDC_KEYWORD, LexerKind("DEFAULT", "VO")), ("TO", XSharpLexer.UDC_KEYWORD, XSharpLexer.TO) },
                UdcPieces(text, matcher, 2));
        }

        // ---- original UDC kind, line starts, one-line lex ------------------------------------

        /// <summary>The kind the compiler's lexer gives <paramref name="word"/> alone with the options of <paramref name="dialect"/>.</summary>
        private static int LexerKind(string word, string dialect)
        {
            var lexer = XSharpLexer.Create(word, "", XsIdeDocument.MapOptions(Options(dialect)));
            return lexer.GetTokenStream().GetTokens().First(t => t.Type >= 0 && t.Channel == 0).Type;
        }

        [Fact]
        public void UdcKeyword_OriginalKindIsLexerKind()
        {
            const string text = "FUNCTION F(x)\r\n DEFAULT x TO 1\r\n RETURN x\r\n";
            var view = Matcher(View(text, "VO"));
            var line = view.PiecesOnLine(1, false);
            var first = line.Single(p => text.Substring(p.Start, p.Length) == "DEFAULT");
            Assert.Equal(XSharpLexer.UDC_KEYWORD, first.Kind);
            Assert.True(first.IsUdcKeyword);
            Assert.Equal(LexerKind("DEFAULT", "VO"), first.OriginalKind);
            Assert.NotEqual(XSharpLexer.UDC_KEYWORD, first.OriginalKind);
            for (int l = 0; l < view.LineCount; l++)
            {
                Assert.All(view.PiecesOnLine(l, false).Where(p => !p.IsUdcKeyword), p => Assert.Equal(p.Kind, p.OriginalKind));
            }
        }

        [Fact]
        public void IdeTokenPiece_FiveArgumentConstructor_OriginalKindIsKind_EqualityIncludesIt()
        {
            var piece = new IdeTokenPiece(XSharpLexer.ID, 3, 2, IdeTokenRole.Code, false);
            Assert.Equal(XSharpLexer.ID, piece.OriginalKind);
            var udc = new IdeTokenPiece(XSharpLexer.UDC_KEYWORD, 3, 2, IdeTokenRole.Code, true, XSharpLexer.ID);
            var other = new IdeTokenPiece(XSharpLexer.UDC_KEYWORD, 3, 2, IdeTokenRole.Code, true, XSharpLexer.DEFAULT);
            Assert.Equal(XSharpLexer.ID, udc.OriginalKind);
            Assert.NotEqual(udc, other);
            Assert.Equal(udc, new IdeTokenPiece(XSharpLexer.UDC_KEYWORD, 3, 2, IdeTokenRole.Code, true, XSharpLexer.ID));
            Assert.Equal(udc.GetHashCode(), new IdeTokenPiece(XSharpLexer.UDC_KEYWORD, 3, 2, IdeTokenRole.Code, true, XSharpLexer.ID).GetHashCode());
            Assert.NotEqual(udc.ToString(), other.ToString());
        }

        [Fact]
        public void LexLine_CodeLine_KindsRolesOffsets()
        {
            const string line = "LOCAL x := 1 // c";
            var view = View("FUNCTION F() AS VOID\r\n RETURN\r\n");
            var pieces = view.LexLine(line, 100);
            Assert.Equal(new[] { XSharpLexer.LOCAL, XSharpLexer.WS, XSharpLexer.ID, XSharpLexer.WS, XSharpLexer.ASSIGN_OP, XSharpLexer.WS,
                XSharpLexer.INT_CONST, XSharpLexer.WS, XSharpLexer.SL_COMMENT }, pieces.Select(p => p.Kind));
            Assert.Equal(new[] { IdeTokenRole.Code, IdeTokenRole.Whitespace, IdeTokenRole.Code, IdeTokenRole.Whitespace, IdeTokenRole.Code,
                IdeTokenRole.Whitespace, IdeTokenRole.Code, IdeTokenRole.Whitespace, IdeTokenRole.Comment }, pieces.Select(p => p.Role));
            Assert.Equal(100, pieces[0].Start);
            Assert.Equal(105, pieces[1].Start);
            Assert.Equal(106, pieces[2].Start);
            for (int i = 1; i < pieces.Count; i++)
            {
                Assert.Equal(pieces[i - 1].End, pieces[i].Start);
            }
            Assert.Equal(100 + line.Length, pieces[pieces.Count - 1].End);
            Assert.All(pieces, p => Assert.False(p.IsUdcKeyword));
            Assert.All(pieces, p => Assert.Equal(p.Kind, p.OriginalKind));
        }

        [Fact]
        public void LexLine_WithRules_UdcFirstWord_Marked()
        {
            var view = View("FUNCTION F(x)\r\n DEFAULT x TO 1\r\n RETURN x\r\n", "VO");
            var rules = UdcDocumentRules.Of(view);
            rules.EnsureBuilt();
            const string line = "DEFAULT y TO 2";
            var pieces = view.LexLine(line, 40, 1, rules);
            Assert.Equal(XSharpLexer.UDC_KEYWORD, pieces[0].Kind);
            Assert.True(pieces[0].IsUdcKeyword);
            Assert.Equal(LexerKind("DEFAULT", "VO"), pieces[0].OriginalKind);
            Assert.Equal(40, pieces[0].Start);
            Assert.Equal(7, pieces[0].Length);
            Assert.Equal(IdeTokenRole.Code, pieces[0].Role);
            var y = pieces.Single(p => line.Substring(p.Start - 40, p.Length) == "y");
            Assert.False(y.IsUdcKeyword);
            Assert.Equal(XSharpLexer.ID, y.Kind);
            // not the first word: no rule matches
            Assert.DoesNotContain(view.LexLine("x := DEFAULT", 0, 1, rules), p => p.IsUdcKeyword);
            // rules null: nothing marked
            Assert.DoesNotContain(view.LexLine(line, 40), p => p.IsUdcKeyword);
        }

        /// <summary>
        /// With the document's rules a piece is a UDC keyword exactly where a rule above the line matches the
        /// line alone; a command word whose rule needs more (ENDIF) is not marked. Rules null: nothing is marked.
        /// </summary>
        [Fact]
        public void LexLine_WithRules_OwnRuleMarked_WordOnlyNotMarked()
        {
            const string text = "#command FOO <x> TO <y> => <y> := <x>\r\nFUNCTION F() AS VOID\r\n LOCAL a AS INT\r\n RETURN\r\n";
            var view = View(text);
            var rules = UdcDocumentRules.Of(view);
            Assert.NotNull(rules);
            rules.EnsureBuilt();
            const string line = "FOO 1 TO a";
            var pieces = view.LexLine(line, 50, 2, rules, e => throw new InvalidOperationException("no fallback expected", e));
            var marked = pieces.Where(p => p.IsUdcKeyword).Select(p => (line.Substring(p.Start - 50, p.Length), p.Kind, p.OriginalKind)).ToArray();
            Assert.Equal(new[] { ("FOO", XSharpLexer.UDC_KEYWORD, XSharpLexer.ID), ("TO", XSharpLexer.UDC_KEYWORD, XSharpLexer.TO) }, marked);
            Assert.All(pieces.Where(p => !p.IsUdcKeyword), p => Assert.Equal(p.Kind, p.OriginalKind));
            // the same pieces otherwise: kinds, starts, lengths and roles as the lex without rules, which marks nothing
            var plain = view.LexLine(line, 50);
            Assert.Equal(plain.Select(p => (p.Start, p.Length, p.Role)), pieces.Select(p => (p.Start, p.Length, p.Role)));
            Assert.DoesNotContain(plain, p => p.IsUdcKeyword);
            // on the directive's own line the rule is not defined yet (ordinal 0)
            Assert.DoesNotContain(view.LexLine(line, 0, 0, rules), p => p.IsUdcKeyword);

            // a command word of the header whose rule needs more than the word: not marked, with rules or without
            var endif = view.LexLine("ENDIF", 0, 2, rules).Single();
            Assert.False(endif.IsUdcKeyword);
            Assert.Equal(XSharpLexer.ENDIF, endif.Kind);
            Assert.False(view.LexLine("ENDIF", 0, 2, null).Single().IsUdcKeyword);
            Assert.False(view.LexLine("ENDIF", 0).Single().IsUdcKeyword);
        }

        /// <summary>A match that throws (here: the rules are not built) marks nothing and calls onFallback.</summary>
        [Fact]
        public void LexLine_WithRules_MatchThrows_NoMarkingAndFallback()
        {
            // a #define of its own: a rule-set key no other test has built
            var view = PendingView("#define LEXLINE_" + Guid.NewGuid().ToString("N") + "\r\nFUNCTION F() AS VOID\r\n RETURN\r\n");
            var rules = UdcDocumentRules.Of(view);
            Assert.False(rules.IsBuilt);
            var failures = new List<Exception>();
            var endif = view.LexLine("ENDIF", 0, 2, rules, failures.Add).Single();
            Assert.False(endif.IsUdcKeyword);
            Assert.Equal((XSharpLexer.ENDIF, XSharpLexer.ENDIF), (endif.Kind, endif.OriginalKind));
            Assert.IsType<InvalidOperationException>(Assert.Single(failures));
        }

        private static (string Text, int Kind, int OriginalKind)[] UdcPieces(string source, IdeTokenView view, int line)
            => view.PiecesOnLine(line, false).Where(p => p.IsUdcKeyword).Select(p => (source.Substring(p.Start, p.Length), p.Kind, p.OriginalKind)).ToArray();

        /// <summary>
        /// A #xtranslate word in an assignment. The plain view marks no UDC word; the matcher view marks
        /// it, with its rule (line, column, text, type 5).
        /// </summary>
        [Fact]
        public void WithUdcRules_TranslateOutsideUdcStatement_Marked()
        {
            const string text = "#xtranslate MYTR(<x>) => (<x>)\r\nFUNCTION F() AS VOID\r\n LOCAL a AS INT\r\n a := MYTR(1)\r\n RETURN\r\n";
            var view = View(text, "VO");
            var rules = UdcDocumentRules.Of(view);
            rules.EnsureBuilt();
            var matcher = view.WithUdcRules(rules, e => throw new InvalidOperationException("no fallback expected", e));
            Assert.False(view.HasUdcRules);
            Assert.True(matcher.HasUdcRules);

            Assert.Empty(UdcPieces(text, view, 3));
            Assert.Equal(new[] { ("MYTR", XSharpLexer.UDC_KEYWORD, XSharpLexer.ID) }, UdcPieces(text, matcher, 3));
            // the other pieces of the line are the plain view's
            Assert.Equal(view.PiecesOnLine(3, false).Where(p => !p.IsUdcKeyword && text.Substring(p.Start, p.Length) != "MYTR"),
                matcher.PiecesOnLine(3, false).Where(p => !p.IsUdcKeyword));
            int start = text.IndexOf("MYTR(1)", StringComparison.Ordinal);
            Assert.True(matcher.PieceAt(start).IsUdcKeyword);

            var rule = matcher.UdcRuleAt(start);
            Assert.NotNull(rule);
            Assert.Equal((1, 12, "MYTR", 5), (rule.Line, rule.Column, rule.Text, rule.UdcType));
            Assert.Null(view.UdcRuleAt(start));
            Assert.Null(matcher.UdcRuleAt(start + 4));                              // the '(' after it: no UDC piece
            Assert.Null(matcher.UdcRuleAt(text.IndexOf("a :=", StringComparison.Ordinal)));
        }

        /// <summary>
        /// A stray ENDIF; the header rule needs more than the word (#command ENDIF &lt;*any*&gt;), so the matcher view
        /// does not mark it (and the plain view marks no UDC word at all).
        /// </summary>
        [Fact]
        public void WithUdcRules_HeaderWordWithoutMatch_Unmarked()
        {
            const string text = "FUNCTION F() AS VOID\r\n ENDIF\r\n DEFAULT x TO 1\r\n RETURN\r\n";
            var view = View(text, "VO");
            var rules = UdcDocumentRules.Of(view);
            rules.EnsureBuilt();
            var matcher = view.WithUdcRules(rules, e => throw new InvalidOperationException("no fallback expected", e));

            Assert.Empty(UdcPieces(text, view, 1));
            Assert.Empty(UdcPieces(text, matcher, 1));
            var endif = matcher.PiecesOnLine(1, false).Single(p => p.Role == IdeTokenRole.Code && p.Kind != XSharpLexer.EOS);
            Assert.Equal((XSharpLexer.ENDIF, XSharpLexer.ENDIF, false), (endif.Kind, endif.OriginalKind, endif.IsUdcKeyword));
            Assert.Null(matcher.UdcRuleAt(endif.Start));
            // the header's DEFAULT ... TO: the plain view marks nothing, the matcher marks both
            Assert.Empty(UdcPieces(text, view, 2));
            Assert.Equal(new[] { ("DEFAULT", XSharpLexer.UDC_KEYWORD, XSharpLexer.ID), ("TO", XSharpLexer.UDC_KEYWORD, XSharpLexer.TO) },
                UdcPieces(text, matcher, 2));
            var rule = matcher.UdcRuleAt(text.IndexOf("DEFAULT", StringComparison.Ordinal));
            Assert.Equal(("DEFAULT", 4), (rule.Text, rule.UdcType));
            Assert.Equal(rule, matcher.UdcRuleAt(text.IndexOf("TO 1", StringComparison.Ordinal)));
        }

        /// <summary>
        /// A match that throws (the test hook, keyed by the document path): the statement keeps the plain view's
        /// pieces (no UDC marking) and onFallback is called once for it (the statement's result is cached); no rule location.
        /// </summary>
        [Fact]
        public void WithUdcRules_MatchThrows_NoMarkingAndCallback()
        {
            string path = Path.Combine(Path.GetTempPath(), "withudcrules-" + Guid.NewGuid().ToString("N") + ".prg");
            const string text = "FUNCTION F() AS VOID\r\n DEFAULT x TO 1\r\n ENDIF\r\n RETURN\r\n";
            var view = XsIdeDocument.Parse(text, new IdeParseOptions { Dialect = "VO", VsValues = new[] { "dialect:VO" }, SourcePath = path })
                .Current.Tokens;
            var rules = UdcDocumentRules.Of(view);
            rules.EnsureBuilt();
            var previous = UdcDocumentRules.FaultForTests;
            UdcDocumentRules.FaultForTests = (operation, p) => operation == "match" && p == path ? new InvalidDataException("test match") : null;
            try
            {
                var failures = new List<Exception>();
                var matcher = view.WithUdcRules(rules, failures.Add);
                for (int line = 0; line < view.LineCount; line++)
                {
                    Assert.Equal(view.PiecesOnLine(line, false), matcher.PiecesOnLine(line, false));
                }
                Assert.Empty(UdcPieces(text, matcher, 1));
                Assert.Empty(UdcPieces(text, matcher, 2));
                Assert.Null(matcher.UdcRuleAt(text.IndexOf("DEFAULT", StringComparison.Ordinal)));
                // the tree claimed DEFAULT x TO 1 (the parse ran before the fault), the matcher view marks nothing of it: TreeOnly;
                // the stray ENDIF is an unknown command: Agree
                Assert.Equal(IdeUdcAgreement.TreeOnly, matcher.UdcAgreement(1));
                Assert.Equal(IdeUdcAgreement.Agree, matcher.UdcAgreement(2));
                // one per statement with code (lines 0, 1, 2, 3), each once
                Assert.Equal(4, failures.Count);
                Assert.All(failures, e => Assert.Equal("test match", Assert.IsType<InvalidDataException>(e).Message));
            }
            finally
            {
                UdcDocumentRules.FaultForTests = previous;
            }
        }

        /// <summary>
        /// A view over rules that are not built yet marks nothing, but does not keep that: once the rules
        /// are built, the same view marks the statements from the match. Rules not built are no fault (no callback).
        /// </summary>
        [Fact]
        public void WithUdcRules_RulesNotBuilt_UnmarkedNotCached()
        {
            // a #define unique to this test: a rule-set key nothing has built
            string text = "#define NB_" + Guid.NewGuid().ToString("N") + "\r\nFUNCTION F() AS VOID\r\n DEFAULT x TO 1\r\n ENDIF\r\n RETURN\r\n";
            var view = PendingView(text, "VO");
            var rules = UdcDocumentRules.Of(view);
            Assert.False(rules.IsBuilt);
            var failures = new List<Exception>();
            var matcher = view.WithUdcRules(rules, failures.Add);
            int defaultStart = text.IndexOf("DEFAULT", StringComparison.Ordinal);

            Assert.Empty(UdcPieces(text, matcher, 2));
            Assert.Empty(UdcPieces(text, matcher, 3));
            Assert.Null(matcher.UdcRuleAt(defaultStart));

            rules.EnsureBuilt();
            Assert.Equal(new[] { "DEFAULT", "TO" }, UdcPieces(text, matcher, 2).Select(p => p.Text));
            Assert.Empty(UdcPieces(text, matcher, 3));
            Assert.Equal(("DEFAULT", 4), (matcher.UdcRuleAt(defaultStart).Text, matcher.UdcRuleAt(defaultStart).UdcType));
            Assert.Empty(failures);
        }

        /// <summary>
        /// The lexer of the view's tree: ENDDEFINE is a FoxPro keyword only. In FoxPro it may also start a #command of the standard
        /// header, but the lex without rules marks no UDC word, so the piece keeps its keyword kind.
        /// </summary>
        [Fact]
        public void LexLine_UsesTreeDialect()
        {
            var core = View("FUNCTION F() AS VOID\r\n RETURN\r\n", "Core");
            var fox = View("FUNCTION F()\r\n RETURN\r\n", "FoxPro");
            var corePiece = core.LexLine("ENDDEFINE", 0).Single();
            Assert.Equal(XSharpLexer.ID, corePiece.Kind);
            Assert.Equal(XSharpLexer.ID, corePiece.OriginalKind);
            Assert.False(corePiece.IsUdcKeyword);
            var foxPiece = fox.LexLine("ENDDEFINE", 0).Single();
            Assert.Equal(XSharpLexer.ENDDEFINE, foxPiece.OriginalKind);
            Assert.True(XsIdeAdapter.IsStandardHeaderCommandWord("ENDDEFINE", "FoxPro"));
            Assert.False(foxPiece.IsUdcKeyword);
            Assert.Equal(XSharpLexer.ENDDEFINE, foxPiece.Kind);
        }

        [Fact]
        public void LexLine_Empty_NoPieces()
        {
            var view = View("FUNCTION F() AS VOID\r\n RETURN\r\n");
            Assert.Empty(view.LexLine("", 0));
            Assert.Empty(view.LexLine("", 17));
        }

        [Fact]
        public void LineStart_EveryLine()
        {
            const string text = "FUNCTION F() AS VOID\r\n LOCAL x\n x := 1\r RETURN\r\n\n";
            var view = View(text);
            var lines = LanguageService.CodeAnalysis.Text.SourceText.From(text).Lines;
            Assert.Equal(lines.Count, view.LineCount);
            for (int i = 0; i < lines.Count; i++)
            {
                Assert.Equal(lines[i].Start, view.LineStart(i));
            }
            Assert.Equal(LineStarts(text), Enumerable.Range(0, view.LineCount).Select(view.LineStart));
        }

        /// <summary>
        /// A DO name WITH args line is a DoStatement in every dialect, no longer an opaque
        /// UdcStatement. Its colors are those of before: the UdcStatement marking (Classify) gave UDC_KEYWORD only to a first token that a
        /// command word of the standard header accounts for, and DO is none in VO or Core, so the pieces are the old lexer's, no UDC word.
        /// </summary>
        [Theory]
        [InlineData("VO")]
        [InlineData("Core")]
        public void DoWithLine_PiecesAsBefore(string dialect)
        {
            const string text = "FUNCTION F(x)\r\n DO MyProc WITH x, 2\r\n DO MyProc\r\n RETURN x\r\n";
            Assert.False(XsIdeAdapter.IsStandardHeaderCommandWord("DO", dialect));
            var view = View(text, dialect);
            AssertLine(text, view, 1,
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("DO", XSharpLexer.DO, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("MyProc", XSharpLexer.ID, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("WITH", XSharpLexer.WITH, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("x", XSharpLexer.ID, IdeTokenRole.Code),
                P(",", XSharpLexer.COMMA, IdeTokenRole.Code),
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("2", XSharpLexer.INT_CONST, IdeTokenRole.Code),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            Assert.DoesNotContain(view.PiecesOnLine(1, false), p => p.IsUdcKeyword);
            Assert.DoesNotContain(view.PiecesOnLine(2, false), p => p.IsUdcKeyword);
            AssertCoversLines(text, view);
            AssertMatchesOld(text, dialect, view);
        }

        /// <summary>
        /// The old lexer reads "/* start ... #endif ... end */" as one comment, so the #endif is no directive and everything behind the
        /// #ifdef is excluded (DEFOUT channel); the tree has the same as one disabled text. Re-lexed as a whole, the comment is one
        /// Excluded ML_COMMENT piece over three lines, its line breaks included, as the old lexer's token.
        /// </summary>
        [Fact]
        public void BlockCommentFromExcludedBranch_ExcludedToTheCommentEnd()
        {
            const string text = "#ifdef FOO\r\nx := 1 /* start\r\n#endif\r\nend */ y := 2\r\nFUNCTION F() AS VOID\r\n RETURN\r\n";
            var view = View(text);
            var comment = new IdeTokenPiece(XSharpLexer.ML_COMMENT, text.IndexOf("/*", StringComparison.Ordinal),
                text.IndexOf("*/", StringComparison.Ordinal) + 2 - text.IndexOf("/*", StringComparison.Ordinal), IdeTokenRole.Excluded, false);
            Assert.Equal(comment, view.PiecesOnLine(1, false).Last());
            Assert.Equal(new[] { comment }, view.PiecesOnLine(2, false));         // the "#endif" line: only the comment
            Assert.Equal(comment, view.PiecesOnLine(3, false).First());
            AssertLine(text, view, 4,
                P("FUNCTION", XSharpLexer.FUNCTION, IdeTokenRole.Excluded),
                P(" ", XSharpLexer.WS, IdeTokenRole.Excluded),
                P("F", XSharpLexer.ID, IdeTokenRole.Excluded),
                P("(", XSharpLexer.LPAREN, IdeTokenRole.Excluded),
                P(")", XSharpLexer.RPAREN, IdeTokenRole.Excluded),
                P(" ", XSharpLexer.WS, IdeTokenRole.Excluded),
                P("AS", XSharpLexer.AS, IdeTokenRole.Excluded),
                P(" ", XSharpLexer.WS, IdeTokenRole.Excluded),
                P("VOID", XSharpLexer.VOID, IdeTokenRole.Excluded),
                P("\r\n", XSharpLexer.EOS, IdeTokenRole.Code));
            AssertCoversLines(text, view);
            AssertMatchesOld(text, "Core", view);
        }

        /// <summary>A block comment wholly inside an excluded branch is one Excluded ML_COMMENT piece over its lines.</summary>
        [Fact]
        public void BlockCommentInsideExcludedBranch_OnePieceOverItsLines()
        {
            const string text = "#ifdef FOO\r\n x := 1 /* a\r\n   b\r\n c */ y := 2\r\n#endif\r\nFUNCTION F() AS VOID\r\n RETURN\r\n";
            var view = View(text);
            int start = text.IndexOf("/*", StringComparison.Ordinal);
            var comment = new IdeTokenPiece(XSharpLexer.ML_COMMENT, start, text.IndexOf("*/", StringComparison.Ordinal) + 2 - start, IdeTokenRole.Excluded, false);
            Assert.Equal(comment, view.PiecesOnLine(1, false).Last());
            Assert.Equal(new[] { comment }, view.PiecesOnLine(2, false));
            Assert.Equal(comment, view.PiecesOnLine(3, false).First());
            AssertCoversLines(text, view);
            AssertMatchesOld(text, "Core", view);
        }

        /// <summary>
        /// Excluded "//" and USING lines keep their lexer kinds, so the colorizer finds their runs as on the old path.
        /// Also a #define and a nested directive inside the branch.
        /// </summary>
        [Fact]
        public void ExcludedRuns_KeepTheirKinds()
        {
            const string text = "#ifdef FOO\r\n// a\r\n// b\r\nUSING System\r\nUSING System.IO\r\n/// <summary>d</summary>\r\n#define Y 2\r\n#ifdef BAR\r\n z\r\n#endif\r\n#endif\r\nFUNCTION F() AS VOID\r\n RETURN\r\n";
            var view = View(text);
            AssertLine(text, view, 1,
                P("// a", XSharpLexer.SL_COMMENT, IdeTokenRole.Excluded),
                P("\r\n", XSharpLexer.NL, IdeTokenRole.EndOfLine));
            Assert.Equal(XSharpLexer.SL_COMMENT, view.PiecesOnLine(2, false)[0].Kind);
            Assert.Equal(new IdeTokenPiece(XSharpLexer.USING, text.IndexOf("USING System\r", StringComparison.Ordinal), 5, IdeTokenRole.Excluded, false), view.PiecesOnLine(3, false)[0]);
            Assert.Equal(XSharpLexer.USING, view.PiecesOnLine(4, false)[0].Kind);
            Assert.Equal(IdeTokenRole.Excluded, view.PiecesOnLine(4, false)[0].Role);
            AssertCoversLines(text, view);
            AssertMatchesOld(text, "Core", view);
        }

        /// <summary>
        /// An excluded branch is lexed on the first request for one of its lines, once for the whole branch, and not again for
        /// a later version whose tree keeps the branch's green trivia (an incremental edit elsewhere).
        /// </summary>
        [Fact]
        public void ExcludedBranch_LexedOncePerGreenTrivia()
        {
            const string text = "FUNCTION F() AS VOID\r\n#ifdef FOO\r\n x := 1\r\n y := 2\r\n#endif\r\n RETURN\r\n\r\nFUNCTION G() AS INT\r\n    LOCAL a := 1 AS INT\r\n    RETURN a\r\n";
            var doc = XsIdeDocument.Parse(text, Options("Core"));
            var lexer = new SourceTriviaLexer();
            var view = new IdeTokenView(doc.Tree, lexer);
            Assert.Equal(0, lexer.LexedCount);                       // nothing lexed on construction
            Assert.Equal(IdeTokenRole.Excluded, view.PiecesOnLine(2, false)[1].Role);
            Assert.Equal(1, lexer.LexedCount);
            view.PiecesOnLine(3, false);
            Assert.Equal(1, lexer.LexedCount);                       // the same branch: lexed as a whole
            var result = doc.Update(new[] { new IdeTextChange(text.IndexOf("a := 1", StringComparison.Ordinal) + 5, 1, "2") });
            Assert.True(result.Stats.Incremental);
            var next = new IdeTokenView(doc.Tree, lexer);
            Assert.Equal(IdeTokenRole.Excluded, next.PiecesOnLine(3, false)[1].Role);
            Assert.Equal(1, lexer.LexedCount);                       // the branch's green trivia was reused
        }

        /// <summary>
        /// Skipped-token and command-text trivia are re-lexed with the rest of their lines once per green trivia: a later
        /// request for the same line, and the view of a later version whose tree keeps the trivia (an incremental edit elsewhere),
        /// do not lex it again; an edit on the trivia's own line lexes it again.
        /// </summary>
        [Fact]
        public void SkippedTokens_LexedOncePerGreenTrivia()
        {
            const string text = "FUNCTION F() AS VOID\r\n    x := 1 ) )\r\n    RETURN\r\n\r\nFUNCTION G() AS INT\r\n    LOCAL a := 1 AS INT\r\n    RETURN a\r\n";
            var doc = XsIdeDocument.Parse(text, Options("Core"));
            var lexer = new SourceTriviaLexer();
            var view = new IdeTokenView(doc.Tree, lexer);
            var line = view.PiecesOnLine(1, false);
            Assert.Contains(line, p => p.Kind == XSharpLexer.RPAREN);      // the skipped ") )" are pieces of the line
            Assert.Equal(1, lexer.InLineLexedCount);
            Assert.Equal(line, new IdeTokenView(doc.Tree, lexer).PiecesOnLine(1, false));
            Assert.Equal(1, lexer.InLineLexedCount);                 // the same green trivia: not lexed again
            var result = doc.Update(new[] { new IdeTextChange(text.IndexOf("a := 1", StringComparison.Ordinal) + 5, 1, "2") });
            Assert.True(result.Stats.Incremental);
            var next = new IdeTokenView(doc.Tree, lexer);
            Assert.Equal(line, next.PiecesOnLine(1, false));
            Assert.Equal(1, lexer.InLineLexedCount);                 // the trivia's green node was reused
            AssertMatchesOld(doc.Text, "Core", next);
            var onLine = doc.Update(new[] { new IdeTextChange(doc.Text.IndexOf("x := 1", StringComparison.Ordinal) + 5, 1, "3") });
            Assert.Null(onLine.File.Crash);
            var last = new IdeTokenView(doc.Tree, lexer);
            last.PiecesOnLine(1, false);
            Assert.Equal(2, lexer.InLineLexedCount);                 // the text in front of the trivia changed: lexed again
            AssertMatchesOld(doc.Text, "Core", last);
        }

        /// <summary>
        /// An <see cref="ITriviaLexer"/> over a <see cref="SourceTriviaLexer"/> that records the green trivia of the LexInLine calls
        /// and, once <see cref="Replacement"/> is set, hands that green trivia to the inner lexer instead of one of the same width.
        /// </summary>
        private sealed class SharingTriviaLexer : ITriviaLexer
        {
            internal SharingTriviaLexer(SourceTriviaLexer inner)
            {
                Inner = inner;
            }

            internal readonly SourceTriviaLexer Inner;
            internal LanguageService.CodeAnalysis.GreenNode? Replacement;
            internal readonly List<LanguageService.CodeAnalysis.GreenNode> InLine = new List<LanguageService.CodeAnalysis.GreenNode>();
            internal int Replaced;

            public List<LexedToken> Lex(XsSyntaxTree tree, int start, int end) => Inner.Lex(tree, start, end);

            public TriviaToken[] LexTrivia(XsSyntaxTree tree, LanguageService.CodeAnalysis.GreenNode trivia, int start) => Inner.LexTrivia(tree, trivia, start);

            public TriviaToken[] LexInLine(XsSyntaxTree tree, LanguageService.CodeAnalysis.GreenNode trivia, int start)
            {
                if (Replacement != null && trivia.FullWidth == Replacement.FullWidth)
                {
                    trivia = Replacement;
                    Replaced++;
                }
                InLine.Add(trivia);
                return Inner.LexInLine(tree, trivia, start);
            }
        }

        /// <summary>
        /// The LexInLine cache of a green trivia holds the text around it on its lines; under another surrounding line
        /// text the same green trivia is lexed again and the view maps the result by its own context, and back under the first
        /// text again. An incremental update makes a new green trivia for an edit on the trivia's line (six edits tried: in front of
        /// it, behind it, in another statement of the line, in the comment behind it), so the second tree gets the first tree's green
        /// trivia handed in for its own skipped trivia of the same text and width.
        /// </summary>
        [Fact]
        public void SkippedTokens_LexInLineCache_InvalidatedByLineContext()
        {
            const string first = "FUNCTION F() AS VOID\r\n    x := 1 ) )\r\n    RETURN\r\n";
            const string second = "FUNCTION F() AS VOID\r\n    LOCAL abc := 12 AS INT\r\n    abc += 345 ) )\r\n    RETURN\r\n";
            // one document, so that both trees have the same options (the cache compares them by reference)
            var doc = XsIdeDocument.Parse(first, Options("Core"));
            var firstTree = doc.Tree;
            Assert.Null(doc.Update(new[] { new IdeTextChange(0, first.Length, second) }).File.Crash);
            var secondTree = doc.Tree;
            Assert.Equal(second, doc.Text);
            Assert.Same(firstTree.Options, secondTree.Options);
            var cache = new SourceTriviaLexer();
            var lexer = new SharingTriviaLexer(cache);
            var firstLine = new IdeTokenView(firstTree, lexer).PiecesOnLine(1, false);
            Assert.Contains(firstLine, p => p.Kind == XSharpLexer.RPAREN);
            Assert.Single(lexer.InLine);
            Assert.Equal(1, cache.InLineLexedCount);
            lexer.Replacement = lexer.InLine[0];

            var secondView = new IdeTokenView(secondTree, lexer);
            var secondLine = secondView.PiecesOnLine(2, false);
            Assert.Equal(1, lexer.Replaced);                                // the second tree's skipped ") )" got the first green trivia
            Assert.Equal(2, cache.InLineLexedCount);                         // another line text around it: lexed again
            Assert.Contains(secondLine, p => p.Kind == XSharpLexer.RPAREN && second.Substring(p.Start, 1) == ")");
            AssertMatchesOld(second, "Core", secondView);                    // mapped by its own context

            Assert.Equal(secondLine, new IdeTokenView(secondTree, lexer).PiecesOnLine(2, false));
            Assert.Equal(2, cache.InLineLexedCount);                         // the same text around it: from the cache
            var again = new IdeTokenView(firstTree, lexer);
            Assert.Equal(firstLine, again.PiecesOnLine(1, false));
            Assert.Equal(3, cache.InLineLexedCount);                         // the first text again: lexed again
            AssertMatchesOld(first, "Core", again);
        }

        /// <summary>
        /// Color seam: the old lexer's token list ends with an EOF token (type -1, empty, at the end of the text, on the
        /// last line), and the core's run scan (old ScanForLastToken, bound tokens.Count - 2) counts it: without it a run of //
        /// lines at the end of a file ended one line earlier (or not at all) on the new path. The view ends with the same piece.
        /// </summary>
        [Theory]
        [InlineData("FUNCTION F() AS VOID\r\n RETURN\r\n\r\n// a\r\n// b\r\n")]
        [InlineData("FUNCTION F() AS VOID\r\n RETURN\r\n\r\n// a\r\n// b")]
        [InlineData("// a")]
        [InlineData("")]
        public void EndOfFile_LastPieceIsTheOldLexersEof(string text)
        {
            var view = View(text);
            var tokens = XsTokenAdapter.LexFileTokens(text, XsIdeDocument.MapOptions(Options("Core")), "", false, out _, out _);
            var eof = tokens[tokens.Count - 1];
            Assert.Equal(-1, eof.Type);
            var expected = new IdeTokenPiece(eof.Type, eof.StartIndex, 0, IdeTokenRole.Code, false);
            var last = view.PiecesOnLine(view.LineCount - 1, false);
            Assert.NotEmpty(last);
            Assert.Equal(expected, last[last.Count - 1]);
            Assert.Equal(expected, view.PieceAt(text.Length));
            Assert.Equal(1, AllPieces(view).Count(p => p.Kind == -1));
        }

        [Fact]
        public void EmptyFile_OneLineWithTheEndOfFileOnly()
        {
            var view = View("");
            var eof = new IdeTokenPiece(IdeTokenView.EndOfFileKind, 0, 0, IdeTokenRole.Code, false);
            Assert.Equal(1, view.LineCount);
            Assert.Equal(new[] { eof }, view.PiecesOnLine(0, false));
            Assert.Equal(new[] { eof }, view.PiecesOnLine(0, true));
            Assert.Equal(eof, view.PieceAt(0));
            Assert.Equal(0, view.LineOf(0));
            Assert.Equal(0, view.LineOf(5));
        }

        [Fact]
        public void LastLineWithoutEol_EndsWithAnEmptyEosAndTheEndOfFile()
        {
            const string text = "FUNCTION F() AS VOID\r\n RETURN";
            var view = View(text);
            Assert.Equal(2, view.LineCount);
            AssertLine(text, view, 1,
                P(" ", XSharpLexer.WS, IdeTokenRole.Whitespace),
                P("RETURN", XSharpLexer.RETURN, IdeTokenRole.Code),
                P("", XSharpLexer.EOS, IdeTokenRole.Code),
                P("", IdeTokenView.EndOfFileKind, IdeTokenRole.Code));
            Assert.Equal(new IdeTokenPiece(IdeTokenView.EndOfFileKind, text.Length, 0, IdeTokenRole.Code, false), view.PieceAt(text.Length));
            Assert.Equal(new IdeTokenPiece(IdeTokenView.EndOfFileKind, text.Length, 0, IdeTokenRole.Code, false), view.PieceAt(text.Length + 10));
            Assert.Equal(1, view.LineOf(text.Length));
            AssertCoversLines(text, view);
            AssertMatchesOld(text, "Core", view);
        }

        /// <summary>A fixture with every kind of trivia: <see cref="IdeTokenView.PieceAt"/> at every offset is the piece that covers it.</summary>
        private const string Mixed =
            "/// <summary>doc</summary>\r\n" +
            "#define X 1 // c\r\n" +
            "#ifdef FOO\r\n" +
            "    x := 1 // c\r\n" +
            "\r\n" +
            "#else\r\n" +
            "#endif\r\n" +
            "#command BAR <x> => QOut(<x>) ;\r\n" +
            "   // more\r\n" +
            "FUNCTION F() AS INT\r\n" +
            "    LOCAL a[1][2] /* m\r\n" +
            "    l */ LOCAL x := 1 + ;   // after\r\n" +
            "      2\r\n" +
            "    x := 1 ) garbage\r\n" +
            "    ; x := 2\r\n" +
            "    BAR 1\r\n" +
            "    RETURN x";

        [Fact]
        public void PieceAt_EveryOffset_IsThePieceCoveringIt()
        {
            var view = View(Mixed);
            var all = AllPieces(view);
            for (int p = -2; p <= Mixed.Length + 2; p++)
            {
                IdeTokenPiece expected = default;
                foreach (var piece in all)
                {
                    if (piece.Start <= p)
                    {
                        expected = piece;
                    }
                }
                Assert.True(expected.Equals(view.PieceAt(p)), "offset " + p + ": expected " + expected + ", PieceAt " + view.PieceAt(p));
                if (p >= 0 && p < Mixed.Length)
                {
                    Assert.True(expected.Start <= p && p < expected.End);
                }
            }
            AssertCoversLines(Mixed, view);
            // BAR is the word of the file's own #command: the VSParser preprocessor's UDC_KEYWORD; the plain view marks no UDC word
            // the matcher view marks it
            int bar = Mixed.IndexOf("BAR 1", StringComparison.Ordinal);
            var barPiece = view.PieceAt(bar);
            Assert.False(barPiece.IsUdcKeyword);
            Assert.Equal(XSharpLexer.ID, barPiece.Kind);
            Assert.Equal(XSharpLexer.UDC_KEYWORD, Matcher(view).PieceAt(bar).Kind);
            AssertMatchesOld(Mixed, "Core", view, bar, bar + 1, bar + 2);
        }

        [Fact]
        public void LineOf_MatchesTheLineStarts()
        {
            var view = View(Mixed);
            var starts = LineStarts(Mixed);
            for (int p = 0; p <= Mixed.Length; p++)
            {
                int expected = starts.FindLastIndex(s => s <= p);
                Assert.Equal(expected, view.LineOf(p));
            }
            Assert.Equal(0, view.LineOf(-1));
            Assert.Equal(starts.Count - 1, view.LineOf(Mixed.Length + 1));
        }

        [Fact]
        public void Tokens_OneViewPerResult()
        {
            var result = XsIdeDocument.Parse(Mixed, Options("Core")).Current;
            Assert.Same(result.Tokens, result.Tokens);
        }

        /// <summary>The lazily filled line caches: readers on several threads see the pieces a single reader sees.</summary>
        [Fact]
        public void PiecesOnLine_ParallelReaders_SameAsOneReader()
        {
            var text = string.Concat(Enumerable.Repeat(Mixed + "\r\n", 300));
            var expected = Lines(View(text));
            var view = View(text);
            System.Threading.Tasks.Parallel.For(0, 8, worker =>
            {
                // each worker visits the lines in its own order, so the threads race for the same lines
                for (int i = 0; i < expected.Count; i++)
                {
                    int line = (i * 7 + worker * 131) % expected.Count;
                    Assert.Equal(expected[line], view.PiecesOnLine(line, false));
                }
            });
        }

        // ---- incremental equality ----------------------------------------------------------------

        /// <summary>
        /// The keystroke chains of concat-vo and concat-core (the documents and edit list of the facade keystroke run,
        /// Measurements.WriteKeystrokeDocs, seed <see cref="MeasurementSettings.DefaultSeed"/> = 20261009, 300 edits each), run as
        /// FacadeKeystroke runs them (insert, then undo): after each Update the view of the updated tree has the same pieces on every
        /// line as the view of a full parse of the same text.
        /// </summary>
        [Fact]
        public void Chain_IncrementalEqualsFull()
        {
            Assert.Equal(20261009, MeasurementSettings.DefaultSeed);
            var dir = Path.Combine(Path.GetTempPath(), "xs-tokenview-chain-" + Guid.NewGuid().ToString("N"));
            try
            {
                Measurements.WriteKeystrokeDocs(BenchCorpus.Files(), new MeasurementSettings { IncrementalEdits = ChainEdits, IncrementalWarmupEdits = 0 }, dir);
                var list = File.ReadAllLines(Path.Combine(dir, "keystroke-edits.tsv")).Select(l => l.Split('\t')).ToList();
                var docs = list.Where(parts => parts[0] == "doc").ToList();
                Assert.Equal(new[] { "concat-core", "concat-vo" }, docs.Select(d => d[1]));
                var failures = new List<string>[docs.Count];
                var incremental = new int[docs.Count];
                // the two chains are independent: one thread each
                System.Threading.Tasks.Parallel.For(0, docs.Count, d =>
                {
                    failures[d] = new List<string>();
                    var path = docs[d][2];
                    var dialect = docs[d][3];
                    var edits = list.Where(parts => parts[0] == "E" && parts[1] == d.ToString()).Select(parts => (Position: int.Parse(parts[2]), Text: parts[3])).ToList();
                    Assert.Equal(ChainEdits, edits.Count);
                    incremental[d] = RunChain(docs[d][1], path, File.ReadAllText(path), dialect, new[] { "dialect:" + dialect }, edits, failures[d]);
                });
                var all = failures.SelectMany(f => f).ToList();
                Assert.True(all.Count == 0, all.Count + " updates differ from a full parse:\n" + string.Join("\n", all.Take(20)));
                Assert.All(incremental, count => Assert.True(count > 0, "no update of a chain was incremental"));
            }
            finally
            {
                if (Directory.Exists(dir))
                {
                    Directory.Delete(dir, recursive: true);
                }
            }
        }

        /// <summary>
        /// The keystroke chain of a FoxPro document, the concatenated FoxFixtures/*.prg with the
        /// fixture corpus's options (FoxPro, memvar+), 300 edits drawn as the facade keystroke run draws them (seed
        /// <see cref="MeasurementSettings.DefaultSeed"/>, one letter at a uniform position): after each Update the pieces of every line,
        /// OriginalKind included, equal those of a full parse of the same text.
        /// </summary>
        [Fact]
        public void Chain_FoxPro_IncrementalEqualsFull()
        {
            Assert.Equal(20261009, MeasurementSettings.DefaultSeed);
            var folder = Path.Combine(CorpusFiles.RepoRoot, "src", "Compiler", "src", "Compiler", "XSharpSyntax.Tests", "FoxFixtures");
            var sb = new StringBuilder();
            foreach (var file in Directory.GetFiles(folder, "*.prg").OrderBy(f => f, StringComparer.Ordinal))
            {
                if (sb.Length > 0 && sb[sb.Length - 1] != '\n')
                {
                    sb.Append("\r\n");
                }
                sb.Append(File.ReadAllText(file));
            }
            var original = sb.ToString();
            // as Measurements.UniformEdits for one document
            var random = new Random(MeasurementSettings.DefaultSeed);
            var edits = new List<(int Position, string Text)>(ChainEdits);
            for (int i = 0; i < ChainEdits; i++)
            {
                int position = (int)random.NextInt64(original.Length);
                if (position > 0 && position < original.Length && original[position - 1] == '\r' && original[position] == '\n')
                {
                    position--;
                }
                edits.Add((position, ((char)('a' + random.Next(26))).ToString()));
            }
            var dir = Path.Combine(Path.GetTempPath(), "xs-tokenview-foxchain-" + Guid.NewGuid().ToString("N"));
            try
            {
                Directory.CreateDirectory(dir);
                var path = Path.Combine(dir, "concat-fox.prg");
                File.WriteAllText(path, original);
                var failures = new List<string>();
                int incremental = RunChain("concat-fox", path, original, "FoxPro", new[] { "dialect:FoxPro", "memvar+" }, edits, failures);
                Assert.True(failures.Count == 0, failures.Count + " updates differ from a full parse:\n" + string.Join("\n", failures.Take(20)));
                Assert.True(incremental > 0, "no update of the chain was incremental");
            }
            finally
            {
                if (Directory.Exists(dir))
                {
                    Directory.Delete(dir, recursive: true);
                }
            }
        }

        /// <summary>
        /// Runs one keystroke chain as FacadeKeystroke runs it (insert, then undo) and compares the view after each Update with the
        /// view of a full parse of the same text; returns the number of incremental inserts.
        /// </summary>
        private static int RunChain(string name, string path, string original, string dialect, string[] vsValues, List<(int Position, string Text)> edits, List<string> failures)
        {
            // the options of FacadeKeystroke (the editor's update path, fragments included)
            var options = new IdeParseOptions
            {
                Dialect = dialect,
                VsValues = vsValues,
                SourcePath = path,
                Blocks = true,
                Locals = false,
                Comments = true,
            };
            // the full parse for the comparison: the same tree options, no adapter work (the view reads only the tree)
            var fullOptions = new IdeParseOptions
            {
                Dialect = dialect,
                VsValues = vsValues,
                SourcePath = path,
                Blocks = false,
                Locals = false,
                Unsupported = false,
                Comments = false,
            };
            int incremental = 0;
            var originalLines = Lines(XsIdeDocument.Parse(original, fullOptions).Current.Tokens);
            var document = XsIdeDocument.Parse(original, options);
            for (int e = 0; e < edits.Count; e++)
            {
                // as FacadeKeystroke: never between the CR and the LF of a line break
                int position = Math.Min(edits[e].Position, original.Length);
                if (position > 0 && position < original.Length && original[position - 1] == '\r' && original[position] == '\n')
                {
                    position--;
                }
                var inserted = original.Insert(position, edits[e].Text);
                var result = document.Update(new[] { new IdeTextChange(position, 0, edits[e].Text) });
                Assert.Null(result.File.Crash);
                if (result.Stats.Incremental)
                {
                    incremental++;
                }
                Compare(result.Tokens, Lines(XsIdeDocument.Parse(inserted, fullOptions).Current.Tokens), name + " edit " + e + " insert", failures);
                var undone = document.Update(new[] { new IdeTextChange(position, edits[e].Text.Length, "") });
                Assert.Null(undone.File.Crash);
                Compare(undone.Tokens, originalLines, name + " edit " + e + " undo", failures);
            }
            Assert.Equal(original, document.Text);
            return incremental;
        }

        private static List<IdeTokenPiece[]> Lines(IdeTokenView view)
        {
            var result = new List<IdeTokenPiece[]>(view.LineCount);
            for (int line = 0; line < view.LineCount; line++)
            {
                result.Add(view.PiecesOnLine(line, false).ToArray());
            }
            return result;
        }

        // ---- UDC statements ------------------------------------------------------------------------------

        [Fact]
        public void Statement_Continuation_JoinsLines()
        {
            const string text = "FOO 1 ;\r\n   TO a";
            var view = View(text);

            for (int line = 0; line <= 1; line++)
            {
                Assert.True(view.TryGetUdcStatement(line, out int firstLine, out int lastLine, out int start, out string statement), "line " + line);
                Assert.Equal((0, 1, 0), (firstLine, lastLine, start));
                Assert.Equal(text, statement);
            }
        }

        /// <summary>
        /// A statement whose first line starts inside a block comment that ends on it. The comment part is
        /// blanked (the whole-file preprocessor sees it as a hidden token of the line), and the matcher marks DEFAULT and TO.
        /// </summary>
        [Fact]
        public void Statement_AfterBlockCommentEnd_And_Continuation()
        {
            const string text = "/* x\r\n */ DEFAULT y TO 1";
            var result = XsIdeDocument.Parse(text, new IdeParseOptions
            {
                Dialect = "VO",
                VsValues = new[] { "dialect:VO" },
                SourcePath = Path.Combine(Path.GetTempPath(), "udc-statement.prg"),
            }).Current;
            Assert.Null(result.File.Crash);
            var view = result.Tokens;

            Assert.True(view.TryGetUdcStatement(1, out int firstLine, out int lastLine, out int start, out string statement));
            Assert.Equal((1, 1, 6), (firstLine, lastLine, start));
            Assert.Equal("    DEFAULT y TO 1", statement);
            Assert.StartsWith("   ", statement);

            var rules = UdcDocumentRules.Of(view);
            rules.EnsureBuilt();
            var matches = rules.Match(statement, start, firstLine);
            Assert.Equal(new[] { (start + 4, 7), (start + 14, 2) }, matches.Select(m => (m.Start, m.Length)).ToArray());
            Assert.Equal("DEFAULT", text.Substring(matches[0].Start, matches[0].Length));
            Assert.Equal("TO", text.Substring(matches[1].Start, matches[1].Length));

            // behind a ';' continuation of an earlier line: the statement of the second line starts on the first
            const string joined = "x := 1\r\nDEFAULT y ;\r\n   TO 1";
            var joinedView = XsIdeDocument.Parse(joined, new IdeParseOptions
            {
                Dialect = "VO",
                VsValues = new[] { "dialect:VO" },
                SourcePath = Path.Combine(Path.GetTempPath(), "udc-statement.prg"),
            }).Current.Tokens;
            Assert.True(joinedView.TryGetUdcStatement(2, out firstLine, out lastLine, out start, out statement));
            Assert.Equal((1, 2, 8), (firstLine, lastLine, start));
            Assert.Equal("DEFAULT y ;\r\n   TO 1", statement);
            var joinedRules = UdcDocumentRules.Of(joinedView);
            joinedRules.EnsureBuilt();
            Assert.Equal(new[] { "DEFAULT", "TO" },
                joinedRules.Match(statement, start, firstLine).Select(m => joined.Substring(m.Start, m.Length)).ToArray());
        }

        [Fact]
        public void Statement_Skipped_TextExcludedDirectiveComment()
        {
            const string text = "FUNCTION F() AS VOID\r\n"     // 0: a statement
                + " TEXT\r\n"                                  // 1: a statement (the TEXT command)
                + " hello world\r\n"                           // 2: a text line
                + " ENDTEXT\r\n"                               // 3
                + "#ifdef NOTDEFINED\r\n"                      // 4: a directive
                + " ? 1\r\n"                                   // 5: excluded
                + "#endif\r\n"                                 // 6: a directive
                + "#define X 1\r\n"                            // 7: a directive
                + "// a comment\r\n"                           // 8: a comment line
                + "\r\n"                                       // 9: empty
                + " RETURN\r\n";                               // 10: a statement
            var view = View(text, "VO");

            foreach (int line in new[] { 2, 4, 5, 6, 7, 8, 9 })
            {
                Assert.False(view.TryGetUdcStatement(line, out _, out _, out _, out _), "line " + line);
            }
            foreach (int line in new[] { 0, 1, 3, 10 })
            {
                Assert.True(view.TryGetUdcStatement(line, out int firstLine, out int lastLine, out _, out _), "line " + line);
                Assert.Equal((line, line), (firstLine, lastLine));
            }
            Assert.False(view.TryGetUdcStatement(-1, out _, out _, out _, out _));
            Assert.False(view.TryGetUdcStatement(view.LineCount, out _, out _, out _, out _));
        }

        /// <summary>
        /// An ENDTEXT behind a ';' continuation of a text line (C947/R934): the preprocessor's text mode ends there (PP_ENDTEXT), the
        /// line is part of the text line and never matched against the rules (the VSParser build does not mark it).
        /// </summary>
        [Fact]
        public void Statement_Skipped_EndTextBehindContinuation()
        {
            const string text = "FUNCTION F() AS VOID\r\nTEXT TO c\r\nsome text;\r\nENDTEXT\r\n? c\r\n";
            var view = View(text, "VO");

            var endText = view.PiecesOnLine(3, false).First(p => p.Role == IdeTokenRole.Code);
            Assert.Equal(XSharpLexer.PP_ENDTEXT, endText.Kind);
            Assert.False(view.TryGetUdcStatement(3, out _, out _, out _, out _));
            Assert.True(view.TryGetUdcStatement(4, out _, out _, out _, out _));
        }

        /// <summary>
        /// Colorseam class udc-tree-matcher: where the tree (its UdcStatement decision, from the rule set's oracle)
        /// and the matcher view disagree on a line. A stray ENDIF is a UdcStatement no rule accounts for (XS9002): Agree, neither side
        /// marks it. A #xtranslate word that starts a statement is no UdcStatement and the matcher marks it, but a translate does not
        /// change a statement's shape: Agree. A line the parser re-reads as a UdcStatement because a translate rule matches behind its
        /// first token (x MYTR(1)) is known, and the matcher marks MYTR: Agree. A #command rule whose first word is a keyword (NEXT)
        /// marks a line the parser never asks about: MatcherOnly. A matched command (DEFAULT ... TO) and plain code agree; a plain
        /// view (no rules) always agrees. TreeOnly: WithUdcRules_MatchThrows_NoMarkingAndCallback.
        /// </summary>
        [Fact]
        public void UdcAgreement_TreeOnly_MatcherOnly_Agree()
        {
            const string text = "#xtranslate MYTR(<x>) => QOut(<x>)\r\n#command NEXT <x> => NEXT\r\nFUNCTION F() AS VOID\r\n LOCAL i AS INT\r\n ENDIF\r\n"
                + " DEFAULT x TO 1\r\n MYTR(1)\r\n x MYTR(1)\r\n FOR i := 1 TO 2\r\n NEXT i\r\n RETURN\r\n";
            var view = View(text, "VO");
            var matcher = Matcher(view);

            var expected = new[]
            {
                IdeUdcAgreement.Agree,          // the directives
                IdeUdcAgreement.Agree,
                IdeUdcAgreement.Agree,          // FUNCTION
                IdeUdcAgreement.Agree,          // LOCAL
                IdeUdcAgreement.Agree,          // the stray ENDIF: an unknown command
                IdeUdcAgreement.Agree,          // DEFAULT x TO 1
                IdeUdcAgreement.Agree,          // MYTR(1): a translate at the start
                IdeUdcAgreement.Agree,          // x MYTR(1): re-read, MYTR marked
                IdeUdcAgreement.Agree,          // FOR
                IdeUdcAgreement.MatcherOnly,    // NEXT i
                IdeUdcAgreement.Agree,          // RETURN
                IdeUdcAgreement.Agree,          // the empty last line
            };
            Assert.Equal(expected, Enumerable.Range(0, matcher.LineCount).Select(matcher.UdcAgreement).ToArray());
            Assert.Equal(new[] { ("MYTR", XSharpLexer.UDC_KEYWORD, XSharpLexer.ID) }, UdcPieces(text, matcher, 6));
            Assert.All(Enumerable.Range(0, view.LineCount), line => Assert.Equal(IdeUdcAgreement.Agree, view.UdcAgreement(line)));
            Assert.Equal(IdeUdcAgreement.Agree, matcher.UdcAgreement(-1));
            Assert.Equal(IdeUdcAgreement.Agree, matcher.UdcAgreement(matcher.LineCount));
            // the colorseam split: x MYTR(1) has no other parse diagnostic
            Assert.False(matcher.UdcStatementInInvalidCode(7));
        }

        /// <summary>
        /// A statement the parser claimed (DEFAULT ... TO of the VO header) whose first token the matcher view leaves
        /// unmarked while it marks a later piece (the file's #xtranslate MYTR) is TreeOnly. The view takes the rules of the same text
        /// without the standard header, so only the translate matches there.
        /// </summary>
        [Fact]
        public void UdcAgreement_ClaimedFirstUnmarked_LaterPieceMarked_TreeOnly()
        {
            const string text = "#xtranslate MYTR(<x>) => (<x>)\r\nFUNCTION F(x)\r\n DEFAULT x TO MYTR(1)\r\n RETURN x\r\n";
            var view = View(text, "VO");
            var noStd = XsIdeDocument.Parse(text, new IdeParseOptions { Dialect = "VO", VsValues = new[] { "dialect:VO", "nostddefs+" } }).Current.Tokens;
            var otherRules = UdcDocumentRules.Of(noStd);
            otherRules.EnsureBuilt();
            var matcher = view.WithUdcRules(otherRules, e => throw new InvalidOperationException("no fallback expected", e));

            Assert.Equal(new[] { ("MYTR", XSharpLexer.UDC_KEYWORD, XSharpLexer.ID) }, UdcPieces(text, matcher, 2));
            Assert.Equal(IdeUdcAgreement.TreeOnly, matcher.UdcAgreement(2));
            // with the document's own rules both sides claim it
            Assert.Equal(IdeUdcAgreement.Agree, Matcher(view).UdcAgreement(2));
        }

        /// <summary>
        /// An opaque statement no command rule accounts for (PRIVATE, an unknown command, a stray ENDIF behind a ';'
        /// separator) is no UDC disagreement (Agree): neither side marks it.
        /// </summary>
        [Fact]
        public void UdcAgreement_OpaqueStatement_Agree_SeparatorStatement_Agree()
        {
            const string text = "FUNCTION F() AS VOID\r\n PRIVATE p\r\n NOSUCHCOMMAND x y\r\n p := 1 ; ENDIF\r\n RETURN\r\n";
            var matcher = Matcher(View(text, "VO"));

            Assert.Equal(IdeUdcAgreement.Agree, matcher.UdcAgreement(1));
            Assert.Equal(IdeUdcAgreement.Agree, matcher.UdcAgreement(2));
            Assert.Equal(IdeUdcAgreement.Agree, matcher.UdcAgreement(3));
        }

        /// <summary>
        /// Colorseam class matcher-only.keyword-first: a file rule whose first word is a keyword (NEXT) matches the NEXT
        /// line of a FOR loop; the parser never asks about a keyword-first statement, so the line is MatcherOnly and its first code
        /// piece a hard keyword. A soft keyword (DEFAULT) or an identifier is not.
        /// </summary>
        [Fact]
        public void UdcAgreement_KeywordFirstRule_MatcherOnly_HardKeyword()
        {
            const string text = "#command NEXT <x> => NEXT\r\nFUNCTION F() AS VOID\r\n LOCAL i AS INT\r\n FOR i := 1 TO 2\r\n NEXT i\r\n DEFAULT i TO 1\r\n RETURN\r\n";
            var matcher = Matcher(View(text, "VO"));

            Assert.Equal(IdeUdcAgreement.MatcherOnly, matcher.UdcAgreement(4));
            Assert.True(matcher.FirstCodePieceIsHardKeyword(4));
            Assert.True(matcher.FirstCodePieceIsHardKeyword(3));        // FOR
            Assert.False(matcher.FirstCodePieceIsHardKeyword(5));       // DEFAULT: a soft keyword
            Assert.False(matcher.FirstCodePieceIsHardKeyword(-1));
        }

        /// <summary>
        /// Colorseam class tree-only.invalid-code: a UdcStatement whose lines hold a parse diagnostic other than XS9002; an
        /// unknown command alone (XS9002) is not invalid code, nor is a line without a UdcStatement.
        /// </summary>
        [Fact]
        public void UdcStatementInInvalidCode_OtherDiagnosticOnItsLines()
        {
            const string text = "FUNCTION F(x) AS VOID\r\n x := ) ; DEFAULT x TO 1\r\n NOSUCHCOMMAND x\r\n DEFAULT x TO 2\r\n RETURN\r\n";
            var view = View(text, "VO");

            Assert.True(view.UdcStatementInInvalidCode(1));
            Assert.False(view.UdcStatementInInvalidCode(2));
            Assert.False(view.UdcStatementInInvalidCode(3));
            Assert.False(view.UdcStatementInInvalidCode(4));
            Assert.False(view.UdcStatementInInvalidCode(99));
        }

        /// <summary>
        /// The ENDTEXT line of a text block is a statement the matcher reads
        /// and marks (the header's #command ENDTEXT); its ENDTEXT is a token of the TEXT UdcStatement, not the first one: Agree.
        /// </summary>
        [Fact]
        public void UdcAgreement_EndTextOfTextBlock_Agree()
        {
            const string text = "FUNCTION F() AS VOID\r\n LOCAL c\r\n TEXT TO c\r\n abc\r\n ENDTEXT\r\n RETURN c\r\n";
            var matcher = Matcher(View(text, "VO"));

            Assert.Equal(new[] { "ENDTEXT" }, UdcPieces(text, matcher, 4).Select(p => p.Text));
            Assert.All(Enumerable.Range(0, matcher.LineCount), line => Assert.Equal(IdeUdcAgreement.Agree, matcher.UdcAgreement(line)));
        }

        private static void Compare(IdeTokenView updated, List<IdeTokenPiece[]> full, string label, List<string> failures)
        {
            if (updated.LineCount != full.Count)
            {
                failures.Add(label + ": " + updated.LineCount + " lines, full parse " + full.Count);
                return;
            }
            for (int line = 0; line < full.Count; line++)
            {
                var pieces = updated.PiecesOnLine(line, false);
                if (!pieces.SequenceEqual(full[line]))
                {
                    failures.Add(label + ": line " + line + " differs: updated " + string.Join(" ", pieces) + " / full " + string.Join(" ", full[line]));
                    return;
                }
            }
        }
    }
}
