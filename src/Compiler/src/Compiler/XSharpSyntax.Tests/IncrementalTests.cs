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
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.InternalSyntax;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>Entity-level incremental reparse (XsSyntaxTree.WithChangedText, XsIncrementalParser).</summary>
    public class IncrementalTests
    {
        private static readonly XSharpParseOptions Opt = TestParser.VO;

        private const string ThreeMethods =
            "METHOD One() AS INT CLASS Foo\r\n" +
            "    RETURN 1\r\n" +
            "\r\n" +
            "METHOD Two() AS INT CLASS Foo\r\n" +
            "    LOCAL a := 2 AS INT\r\n" +
            "    RETURN a\r\n" +
            "\r\n" +
            "METHOD Three() AS INT CLASS Foo\r\n" +
            "    RETURN 3\r\n";

        private static readonly int PosInSecondBody = ThreeMethods.IndexOf("a := 2", StringComparison.Ordinal) + 1;

        private static GreenNode Green(SyntaxNode node) => node.Green;

        internal static XsSyntaxTree Edit(XsSyntaxTree tree, int position, int deleteLength, string insert)
            => (XsSyntaxTree)tree.WithChangedText(tree.Text.WithChanges(new TextChange(new TextSpan(position, deleteLength), insert)));

        /// <summary>The incremental tree has the new text and the same green structure as a full parse of it.</summary>
        internal static void AssertEqualsFullParse(XsSyntaxTree incremental, XSharpParseOptions options)
        {
            var full = XsSyntaxTree.ParseText(incremental.Text, options, incremental.Mode);
            Assert.Equal(incremental.Text.ToString(), incremental.Root.ToFullString());
            Assert.Equal(TreeDump.Full(full.Root), TreeDump.Full(incremental.Root));
            // the pruned diagnostics walk relies on the error-mark flags of reused green nodes
            Assert.Equal(DiagnosticsDump(full), DiagnosticsDump(incremental));
        }

        private static string DiagnosticsDump(XsSyntaxTree tree)
            => string.Join("\n", tree.GetParseDiagnostics().Select(d => d.Id + " " + d.Location.SourceSpan + " " + d.GetMessage()));

        /// <summary>
        /// Edits of a FoxPro file with a main program (FoxMainProgramSyntax): inside it, a FUNCTION line typed into it and removed,
        /// and the main program appearing and disappearing in front of the first entity; every tree equals the full parse.
        /// </summary>
        [Theory]
        [InlineData("LOCAL x\r\nx = 1\r\n? x\r\nFUNCTION F() AS VOID\r\n    RETURN\r\n", "x = 1", 5, 0, "0")]
        [InlineData("LOCAL x\r\nx = 1\r\n? x\r\nFUNCTION F() AS VOID\r\n    RETURN\r\n", "? x", 0, 0, "y = 2\r\n")]
        [InlineData("LOCAL x\r\nx = 1\r\n? x\r\nFUNCTION F() AS VOID\r\n    RETURN\r\n", "? x", 0, 5, "")]
        [InlineData("LOCAL x\r\nx = 1\r\n? x\r\nFUNCTION F() AS VOID\r\n    RETURN\r\n", "? x", 0, 0, "FUNCTION G() AS VOID\r\n")]
        [InlineData("FUNCTION F() AS VOID\r\n    RETURN\r\n", "FUNCTION F", 0, 0, "x = 1\r\n")]
        [InlineData("FUNCTION F() AS VOID\r\n    RETURN\r\n", "FUNCTION F", 6, 0, "3")]
        [InlineData("PUBLIC gOne\r\nFUNCTION F() AS VOID\r\n    RETURN\r\n", "PUBLIC", 0, 6, "x =")]
        [InlineData("LOCAL x\r\nFUNCTION F() AS VOID\r\n    RETURN\r\nFUNCTION G() AS VOID\r\n    RETURN\r\n", "RETURN", 6, 0, " 1")]
        [InlineData("LOCAL x\r\nCLASS Customers\r\n    METHOD M() AS VOID\r\n        RETURN\r\nEND CLASS\r\n", "CLASS", 2, 3, "1B1")]
        [InlineData("LOCAL x\r\nFUNCTION F() AS VOID\r\n    RETURN\r\n", "FUNCTION", 3, 0, "x")]
        // the first logical line spans physical lines (';' continuation)
        [InlineData("[STAThread];\r\nFUNCTION Start() AS VOID\r\n    RETURN\r\n", "FUNCTION Start", 0, 24, "Start()")]
        [InlineData("FUNCTION ;\r\nStart() AS VOID\r\n    RETURN\r\n", "Start()", 0, 15, "x = 1")]
        public void Incremental_FoxMainProgram_EqualsFull(string source, string anchor, int offset, int delete, string insert)
        {
            var options = ParserFoxClassTests.FoxOptions;
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var tree = XsSyntaxTree.ParseText(SourceText.From(source), options, mode);
                int position = source.IndexOf(anchor, StringComparison.Ordinal) + offset;
                var edited = Edit(tree, position, delete, insert);
                AssertEqualsFullParse(edited, options);
                // and back
                var back = Edit(edited, position, insert.Length, source.Substring(position, delete));
                AssertEqualsFullParse(back, options);
                Assert.Equal(source, back.Text.ToString());
            }
        }

        /// <summary>
        /// An edit that splits a CRLF (STRING\r\n → STR\n) gives a Roslyn CompositeText whose line lookup by position answers the
        /// next line behind it. The line positions of the incremental tree's diagnostics equal those of a parse of the flat text.
        /// </summary>
        [Fact]
        public void Edit_SplittingCrLf_DiagnosticLinesEqualFlatText()
        {
            const string Source = "STATIC GLOBAL a := \"x\" AS STRING\r\nSTATIC GLOBAL b := 1 AS INT\r\n\r\nFUNCTION F( AS VOID\r\n    RETURN\r\n";
            var tree = XsSyntaxTree.ParseText(SourceText.From(Source), XSharpParseOptions.Default);
            tree = Edit(tree, Source.IndexOf("ING\r\n", StringComparison.Ordinal), 4, "");
            var flat = XsSyntaxTree.ParseText(SourceText.From(tree.Text.ToString()), XSharpParseOptions.Default);
            static string Lines(XsSyntaxTree t)
                => string.Join("\n", t.GetParseDiagnostics().Select(d => d.Id + " " + d.Location.GetLineSpan().Span));
            Assert.NotEmpty(flat.GetParseDiagnostics());
            Assert.Equal(Lines(flat), Lines(tree));
        }

        /// <summary>
        /// Over the whole corpus the pruned walk of GetParseDiagnostics (it skips subtrees without the error-mark flag)
        /// finds exactly the marks an unpruned walk of every token finds.
        /// </summary>
        [Fact]
        public void ParseDiagnostics_PrunedWalk_FindsEveryMark()
        {
            foreach (var path in Corpus.Files())
            {
                AssertPrunedWalkFindsEveryMark(Corpus.BaseTree(path), path);
            }
        }

        /// <summary>The start of every mark of the tree, found by walking every node and token (no pruning by the error flag).</summary>
        private static List<int> UnprunedMarks(XsSyntaxTree tree)
        {
            var expected = new List<int>();
            foreach (var item in tree.Root.DescendantNodesAndTokens(n => n is not SkippedEntitySyntax))
            {
                if (item.IsNode)
                {
                    if (item.AsNode() is SkippedEntitySyntax skipped)
                    {
                        // a whole member beyond the nesting budget reports at its NestingTooDeepTrivia (the member's first token)
                        expected.Add(XsParseDiagnostics.TooDeepTrivia(skipped) is { } tooDeep ? tooDeep.FullSpan.Start : skipped.SpanStart);
                    }
                    continue;
                }
                var token = item.AsToken();
                foreach (var trivia in token.LeadingTrivia)
                {
                    // the tail behind a Ctrl-Z end-of-file marker is kept as skipped text without a diagnostic (C910)
                    if (trivia.Kind() == XsSyntaxKind.SkippedTokensTrivia && !XsParseDiagnostics.IsTailBehindEndOfFileMarker(token, trivia))
                    {
                        expected.Add(trivia.FullSpan.Start + (trivia.ToFullString().Length - trivia.ToFullString().TrimStart().Length));
                    }
                    else if (trivia.Kind() == XsSyntaxKind.NestingTooDeepTrivia)
                    {
                        expected.Add(trivia.FullSpan.Start);    // the rest of a member beyond the nesting budget, at its first token
                    }
                }
                if (token.IsMissing && token.Kind() != XsSyntaxKind.EOS)
                {
                    expected.Add(token.SpanStart);
                }
                if (token.Node is XsGreenToken { IsUnexpected: true })
                {
                    expected.Add(token.SpanStart);      // an unexpected token: the "unknown command" of an Ide mode UDC line, a memvar keyword, ...
                }
            }
            return expected;
        }

        private static void AssertPrunedWalkFindsEveryMark(XsSyntaxTree tree, string label)
        {
            var expected = UnprunedMarks(tree);
            var actual = tree.GetParseDiagnostics().Select(d => d.Location.SourceSpan.Start).ToList();
            Assert.True(expected.SequenceEqual(actual), label + ": expected " + expected.Count + " diagnostics, got " + actual.Count);
        }

        /// <summary>
        /// The pruned walk also finds the unexpected-token marks (IsUnexpected: the memvar keyword
        /// without the memvar option, a file-wide declaration among the members of a type and a mismatched accessor END keyword (all
        /// three Compiler mode only; XS9002 has no Ide mode counterpart), the
        /// "unknown command" of an Ide mode UDC line, the modifier of a lambda parameter behind an untyped one), in Compiler mode too:
        /// each source gives at least one unexpected-token mark in the mode it names, and the pruned walk equals the unpruned one.
        /// </summary>
        [Fact]
        public void ParseDiagnostics_PrunedWalk_FindsUnexpectedTokenMarks_InBothModes()
        {
            var sources = new (string Text, XSharpParseOptions Options, XsParseMode Mode)[]
            {
                ("FUNCTION F() AS VOID\r\nPRIVATE x := 1\r\nPUBLIC y\r\nRETURN\r\n", Opt, XsParseMode.Compiler),
                ("CLASS C\r\nMEMVAR m\r\nFIELD f\r\nMETHOD M() AS VOID\r\nRETURN\r\nEND CLASS\r\n", Opt, XsParseMode.Compiler),
                ("CLASS C\r\nPROPERTY P AS INT\r\nGET\r\nRETURN 1\r\nEND SET\r\nEND PROPERTY\r\nEND CLASS\r\n", Opt, XsParseMode.Compiler),
                ("#command MYCMD <x> => QOut(<x>)\r\nFUNCTION F() AS VOID\r\nMYCMD 1\r\nOTHERCMD 2 3\r\nRETURN\r\n", Opt, XsParseMode.Ide),
                ("FUNCTION F() AS VOID\r\nVAR x := {|a, b AS INT| a}\r\nRETURN\r\n", Opt, XsParseMode.Compiler),
                ("FUNCTION F() AS VOID\r\nVAR x := {|a, b AS INT| a}\r\nRETURN\r\n", Opt, XsParseMode.Ide),
            };
            foreach (var (text, options, mode) in sources)
            {
                var tree = XsSyntaxTree.ParseText(SourceText.From(text), options, mode);
                Assert.True(tree.Root.DescendantTokens().Any(t => t.Node is XsGreenToken { IsUnexpected: true }), mode + " has no unexpected token: " + text.Replace("\r\n", "|"));
                AssertPrunedWalkFindsEveryMark(tree, mode + " " + text.Replace("\r\n", "|"));
            }
        }

        /// <summary>The pruned walk also equals the unpruned one for every corpus file parsed in Compiler mode (marks of the memvar diagnostics, stray END lines, ...).</summary>
        [Fact]
        public void ParseDiagnostics_PrunedWalk_FindsEveryMark_CompilerMode()
        {
            foreach (var path in Corpus.Files())
            {
                var tree = XsSyntaxTree.ParseText(SourceText.From(File.ReadAllText(path)), Corpus.OptionsFor(path), XsParseMode.Compiler);
                AssertPrunedWalkFindsEveryMark(tree, path);
            }
        }

        [Fact]
        public void Incremental_TypeCharInMethodBody_ReusesOtherEntities()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(ThreeMethods), Opt);
            var t1 = (XsSyntaxTree)t0.WithChangedText(t0.Text.WithChanges(new TextChange(new TextSpan(PosInSecondBody, 0), "x")));
            Assert.True(t1.LastParseWasIncremental);
            Assert.Same(Green(t0.Root.Members[0]), Green(t1.Root.Members[0]));
            Assert.Same(Green(t0.Root.Members[2]), Green(t1.Root.Members[2]));
            Assert.NotSame(Green(t0.Root.Members[1]), Green(t1.Root.Members[1]));
            Assert.Equal(TreeDump.Full(XsSyntaxTree.ParseText(t1.Text, Opt).Root), TreeDump.Full(t1.Root));
            Assert.Equal(t1.Text.ToString(), t1.Root.ToFullString());
        }

        [Fact]
        public void Incremental_KeepsModeOptionsAndTypedHelper()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(ThreeMethods), Opt, XsParseMode.Compiler);
            var newText = t0.Text.WithChanges(new TextChange(new TextSpan(PosInSecondBody, 0), "x"));
            var t1 = t0.ParseIncremental(newText);
            Assert.True(t1.LastParseWasIncremental);
            Assert.Equal(XsParseMode.Compiler, t1.Mode);
            Assert.Same(t0.Options, t1.Options);
            Assert.Same(newText, t1.Text);
            AssertEqualsFullParse(t1, Opt);
        }

        /// <summary>
        /// An edit of a #command line reparses in full, as every directive edit, so the new tree has
        /// the new rule set; an edit in a body is incremental, keeps the tree's rule set and checks a typed command line against it.
        /// </summary>
        [Fact]
        public void Edit_CommandDirective_ReparsesFully()
        {
            const string src = "#command MYCMD <x> <y> => QOut(<x>, <y>)\r\n" +
                "FUNCTION One() AS VOID\r\n" +
                "    MYCMD 1 2\r\n" +
                "    RETURN\r\n" +
                "\r\n" +
                "FUNCTION Two() AS VOID\r\n" +
                "    RETURN\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            Assert.Empty(t0.GetParseDiagnostics());
            Assert.True(t0.UdcOracle!.IsCommandWord("MYCMD", src.Length));

            // the rule renamed: a directive edit, a full parse with the new rule set, so MYCMD 1 2 is an unknown command now
            var t1 = Edit(t0, src.IndexOf("MYCMD", StringComparison.Ordinal), 5, "OTHER");
            Assert.False(t1.LastParseWasIncremental);
            Assert.True(t1.UdcOracle!.IsCommandWord("OTHER", src.Length));
            Assert.False(t1.UdcOracle.IsCommandWord("MYCMD", src.Length));
            Assert.Equal(9002, Assert.Single(t1.GetParseDiagnostics()).Code);
            AssertEqualsFullParse(t1, Opt);

            // lines typed into the body of Two: incremental, the same rule set, the unknown command is reported
            var t2 = Edit(t0, src.LastIndexOf("    RETURN", StringComparison.Ordinal), 0, "    MYCMD 3 4\r\n    FOOBAR 5 6\r\n");
            Assert.True(t2.LastParseWasIncremental);
            Assert.Same(t0.UdcRuleSet, t2.UdcRuleSet);
            Assert.Equal(9002, Assert.Single(t2.GetParseDiagnostics()).Code);
            AssertEqualsFullParse(t2, Opt);
        }

        [Fact]
        public void Incremental_FullParseTree_IsNotIncremental()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(ThreeMethods), Opt);
            Assert.False(t0.LastParseWasIncremental);
        }

        [Fact]
        public void Incremental_EditOpensBlockComment_EqualsFullParse()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(ThreeMethods), Opt);
            var t1 = Edit(t0, PosInSecondBody, 0, "/*");
            Assert.False(t1.LastParseWasIncremental);       // the comment runs past the entity end
            AssertEqualsFullParse(t1, Opt);
        }

        // ---- only real cross-line lexer state forces a fallback ----

        private const string CommentMethods =
            "/// <include file=\"Gui.xml\" path=\"doc/Window/*\" />\r\n" +
            "METHOD One() AS INT CLASS Foo\r\n" +
            "    // Background Color of Title, Text, and Button /* not a block comment\r\n" +
            "    LOCAL s := \"/* in a string */\" AS STRING\r\n" +
            "    SELF:Text := s\r\n" +
            "    RETURN 1\r\n" +
            "\r\n" +
            "METHOD Two() AS INT CLASS Foo\r\n" +
            "    /* a block comment\r\n" +
            "       over two lines */\r\n" +
            "    RETURN 2\r\n" +
            "\r\n" +
            "METHOD Three() AS INT CLASS Foo\r\n" +
            "    RETURN 3\r\n";

        [Theory]
        [InlineData("doc/Window/*", 4)]                     // "/*" inside a /// doc comment
        [InlineData("Background Color", 3)]                 // a // comment with "/*" and the word Text
        [InlineData("/* in a string", 5)]                   // "/*" inside a string literal
        [InlineData("SELF:Text", 7)]                        // Text as an identifier
        [InlineData("a block comment", 2)]                  // inside a block comment that stays inside the entity
        public void Incremental_NoRealLexerStateChange_StaysIncremental(string anchor, int offset)
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(CommentMethods), Opt);
            var t1 = Edit(t0, CommentMethods.IndexOf(anchor, StringComparison.Ordinal) + offset, 0, "x");
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t1, Opt);
        }

        [Theory]
        [InlineData("// Background", 1, 0, "x")]            // "/x/ ... /*": the // comment becomes code, the "/*" a real block comment
        [InlineData("\"/* in a string", 0, 1, "")]          // the string opens later: "/*" becomes a real block comment
        [InlineData("over two lines */", 15, 2, "")]        // removes "*/": the comment runs into the next entity
        [InlineData("RETURN 2", 8, 0, " /*")]               // opens a block comment at the end of the entity
        [InlineData("RETURN 2", 8, 0, " ;")]                // line continuation into the next entity
        public void Incremental_RealLexerStateChange_EqualsFullParse(string anchor, int offset, int delete, string insert)
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(CommentMethods), Opt);
            var t1 = Edit(t0, CommentMethods.IndexOf(anchor, StringComparison.Ordinal) + offset, delete, insert);
            AssertEqualsFullParse(t1, Opt);
        }

        // ---- further cross-line lexer state conditions ----

        [Fact]
        public void Incremental_EditBreaksClassMemberKeyword_ReparsesTwoMembers()
        {
            // "METHOD M2" -> "METHOxD M2": M2's line becomes a statement of M1; M1 and M2 are re-parsed, the rest is reused
            var t0 = XsSyntaxTree.ParseText(SourceText.From(ClassFile), Opt);
            var t1 = Edit(t0, ClassFile.IndexOf("METHOD M2", StringComparison.Ordinal) + 5, 0, "x");
            Assert.Equal(XsReparseOutcome.IncrementalMemberRange, t1.LastReparseOutcome);
            Assert.Equal(3, Class(t1).Members.Count);
            Assert.Same(Green(Class(t0).Members[0]), Green(Class(t1).Members[0]));
            Assert.Same(Green(Class(t0).Members[3]), Green(Class(t1).Members[2]));
            Assert.Same(Green(t0.Root.Members[0]), Green(t1.Root.Members[0]));
            Assert.Same(Green(t0.Root.Members[2]), Green(t1.Root.Members[2]));
            AssertEqualsFullParse(t1, Opt);
        }

        [Fact]
        public void Incremental_EditRestoresClassMemberKeyword_ReparsesRange()
        {
            // the reverse: "METHOxD M2" -> "METHOD M2" splits M1 into two members again
            var broken = ClassFile.Replace("METHOD M2", "METHOxD M2");
            var t0 = XsSyntaxTree.ParseText(SourceText.From(broken), Opt);
            var t1 = Edit(t0, broken.IndexOf("METHOxD", StringComparison.Ordinal) + 5, 1, "");
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
            Assert.Equal(4, Class(t1).Members.Count);
            AssertEqualsFullParse(t1, Opt);
        }

        [Fact]
        public void Incremental_EditInOneLineFieldHead_ReparsesTwoMembers()
        {
            // a class of one-line members (ACE.prg): every edit is a first-line edit
            var src = "CLASS Ace\r\n    PUBLIC CONST A := 1 AS INT\r\n    PUBLIC CONST B := 2 AS INT\r\n    PUBLIC CONST C := 3 AS INT\r\nEND CLASS\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            var t1 = Edit(t0, src.IndexOf("PUBLIC CONST B", StringComparison.Ordinal) + 3, 0, "x");
            Assert.True(t1.LastReparseOutcome is XsReparseOutcome.IncrementalMember or XsReparseOutcome.IncrementalMemberRange,
                t1.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t1, Opt);
        }

        [Fact]
        public void Incremental_ClassMemberBecomesClassEnd_EqualsFullParse()
        {
            // "METHOD N" -> "FUNCTION N" in a VO class without END CLASS: the class ends there, a member range cannot be used
            var src = "CLASS Foo\r\nMETHOD M() AS VOID\r\nRETURN\r\nMETHOD N() AS VOID\r\nRETURN\r\nMETHOD O() AS VOID\r\nRETURN\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            var t1 = Edit(t0, src.IndexOf("METHOD N", StringComparison.Ordinal), "METHOD".Length, "FUNCTION");
            Assert.NotEqual(XsReparseOutcome.IncrementalMemberRange, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Opt);
        }

        [Fact]
        public void Incremental_LongContinuedSignatureBehindEntity_StaysIncremental()
        {
            // the first line of the next member is continued over many physical lines (ACE.prg extern declarations)
            var signature = "PUBLIC STATIC METHOD Next(" + string.Concat(Enumerable.Range(0, 8).Select(i => "p" + i + " AS INT, ;\r\n        ")) + "last AS INT) AS INT\r\n";
            var src = "CLASS Ace\r\n    PUBLIC STATIC METHOD First() AS INT\r\n        RETURN 1\r\n    " + signature + "        RETURN 2\r\nEND CLASS\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            var t1 = Edit(t0, src.IndexOf("RETURN 1", StringComparison.Ordinal) + 7, 0, "0");
            Assert.Equal(XsReparseOutcome.IncrementalMember, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Opt);
        }

        /// <summary>Every single-character insert and delete in the test files gives a tree equal to a full parse.</summary>
        [Theory]
        [InlineData(nameof(ThreeMethods))]
        [InlineData(nameof(ClassFile))]
        [InlineData(nameof(CommentMethods))]
        [InlineData(nameof(IfdefFunctions))]
        [InlineData(nameof(IfdefClass))]
        public void Incremental_ExhaustiveSingleCharEdits_EqualFullParse(string name)
        {
            var src = name switch
            {
                nameof(ThreeMethods) => ThreeMethods,
                nameof(ClassFile) => ClassFile,
                nameof(IfdefFunctions) => IfdefFunctions,
                nameof(IfdefClass) => IfdefClass,
                _ => CommentMethods,
            };
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            for (int pos = 0; pos <= src.Length; pos++)
            {
                foreach (var insert in new[] { "x", " ", "/", "*", ";", "\r\n", "\"" })
                {
                    AssertEqualsFullParse(Edit(t0, pos, 0, insert), Opt);
                }
                if (pos < src.Length)
                {
                    AssertEqualsFullParse(Edit(t0, pos, 1, ""), Opt);
                }
            }
        }

        [Fact]
        public void Incremental_EditInDirective_FallsBackToFullParse()
        {
            var src = ThreeMethods.Replace("METHOD Two", "#define FOO 1\r\nMETHOD Two");
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            var t1 = Edit(t0, src.IndexOf("FOO 1", StringComparison.Ordinal) + 4, 0, "2");
            Assert.False(t1.LastParseWasIncremental);
            Assert.Equal(XsReparseOutcome.PreprocessorTrivia, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Opt);
        }

        private const string IfdefFunctions =
            "FUNCTION First() AS INT\r\n" +
            "    LOCAL a := 1 AS INT\r\n" +
            "#ifdef NOTDEFINED\r\n" +
            "    a := 2\r\n" +
            "#else\r\n" +
            "    a := 3\r\n" +
            "#endif\r\n" +
            "    RETURN a\r\n" +
            "\r\n" +
            "FUNCTION Second() AS INT\r\n" +
            "    LOCAL b := 4 AS INT\r\n" +
            "    RETURN b\r\n";

        /// <summary>
        /// An edit in active code before the #ifdef block of an entity: the old disabled region (shifted by the edit) is
        /// re-applied to the relexed entity, so the excluded branch stays disabled text and the edit stays incremental.
        /// </summary>
        [Fact]
        public void Edit_InsideEntityWithIfdef_StaysIncremental()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(IfdefFunctions), Opt);
            var t1 = Edit(t0, IfdefFunctions.IndexOf("a := 1", StringComparison.Ordinal) + 1, 0, "xy");
            Assert.Equal(XsReparseOutcome.Incremental, t1.LastReparseOutcome);
            Assert.Same(Green(t0.Root.Members[1]), Green(t1.Root.Members[1]));
            Assert.Equal("    a := 2\r\n", DisabledText(t1));
            AssertEqualsFullParse(t1, Opt);
        }

        /// <summary>An edit behind the #endif of the same entity: the disabled region in front of the edit keeps its position.</summary>
        [Fact]
        public void Edit_AfterDisabledBranch_StaysIncremental()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(IfdefFunctions), Opt);
            var t1 = Edit(t0, IfdefFunctions.IndexOf("RETURN a", StringComparison.Ordinal) + 7, 1, "a + 1");
            Assert.Equal(XsReparseOutcome.Incremental, t1.LastReparseOutcome);
            Assert.Equal("    a := 2\r\n", DisabledText(t1));
            AssertEqualsFullParse(t1, Opt);
        }

        /// <summary>
        /// The line break of the last excluded line and blank lines of a branch without code belong to no DisabledTextTrivia,
        /// yet code typed there is excluded: an edit in trivia that shares no directive-free stretch with an active token is
        /// parsed in full.
        /// </summary>
        [Theory]
        [InlineData("RETURN 1\r\n#endif", 8, 0, " + x")]         // behind the last excluded line, in front of its line break
        [InlineData("#ifdef NOTDEFINED\r\n\r\n", 19, 0, "a := 5")]  // in the blank line of a branch without code
        [InlineData("// only comments", 0, 2, "")]               // the comment of a branch without code becomes code
        [InlineData("// leading", 0, 2, "")]                     // the comment that starts an excluded branch becomes code
        public void Edit_InExcludedBranchOutsideDisabledText_FullReparse(string anchor, int offset, int delete, string insert)
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(IfdefClass), Opt);
            var t1 = Edit(t0, IfdefClass.IndexOf(anchor, StringComparison.Ordinal) + offset, delete, insert);
            Assert.False(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t1, Opt);
        }

        /// <summary>
        /// A branch of blank lines only has no disabled text at all (blank lines stay hidden, the preprocessor marks no line
        /// there): code typed into it must not become live. The range has no disabled text, so before the disabled regions were
        /// re-applied this was an incremental reparse that differed from a full parse.
        /// </summary>
        [Fact]
        public void Edit_InBlankExcludedBranch_FullReparse()
        {
            const string src =
                "FUNCTION A() AS INT\r\n" +
                "#ifdef NOTDEFINED\r\n" +
                "\r\n" +
                "#endif\r\n" +
                "    RETURN 1\r\n" +
                "\r\n" +
                "FUNCTION B() AS INT\r\n" +
                "    RETURN 2\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            Assert.Equal(string.Empty, DisabledText(t0));
            var t1 = Edit(t0, src.IndexOf("#ifdef NOTDEFINED\r\n", StringComparison.Ordinal) + 19, 0, "    nothing()");
            Assert.Equal(XsReparseOutcome.PreprocessorTrivia, t1.LastReparseOutcome);
            Assert.Contains("nothing()", DisabledText(t1), StringComparison.Ordinal);
            AssertEqualsFullParse(t1, Opt);
        }

        /// <summary>Edits in active code of a class member with excluded branches (and with an excluded member behind it).</summary>
        [Theory]
        [InlineData("RETURN 2", 7, 0, "0")]
        [InlineData("RETURN 3", 7, 0, "0")]
        public void Edit_ClassMemberWithIfdef_StaysClassMemberIncremental(string anchor, int offset, int delete, string insert)
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(IfdefClass), Opt);
            var t1 = Edit(t0, IfdefClass.IndexOf(anchor, StringComparison.Ordinal) + offset, delete, insert);
            Assert.Equal(XsReparseOutcome.IncrementalMember, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Opt);
        }

        /// <summary>Excluded branches of every shape: comment lines at their edges, blank lines, nested, in class members.</summary>
        private const string IfdefClass =
            "FUNCTION First() AS INT\r\n" +
            "    LOCAL a := 1 AS INT\r\n" +
            "#ifdef NOTDEFINED\r\n" +
            "    // leading comment\r\n" +
            "    a := 2\r\n" +
            "\r\n" +
            "    a := 22 // trailing\r\n" +
            "    // closing comment\r\n" +
            "#else\r\n" +
            "    a := 3\r\n" +
            "#endif\r\n" +
            "#ifdef NOTDEFINED\r\n" +
            "    // only comments\r\n" +
            "#endif\r\n" +
            "#ifdef NOTDEFINED\r\n" +
            "\r\n" +
            "#endif\r\n" +
            "    RETURN a\r\n" +
            "\r\n" +
            "CLASS Foo\r\n" +
            "    METHOD M1() AS INT\r\n" +
            "#ifdef NOTDEFINED\r\n" +
            "        RETURN 1\r\n" +
            "#endif\r\n" +
            "        RETURN 2\r\n" +
            "#ifdef NOTDEFINED\r\n" +
            "    METHOD Gone() AS INT\r\n" +
            "#ifdef ALSO\r\n" +
            "        RETURN 9\r\n" +
            "#endif\r\n" +
            "        RETURN 8\r\n" +
            "#endif\r\n" +
            "    METHOD M2() AS INT\r\n" +
            "        RETURN 3\r\n" +
            "END CLASS\r\n" +
            "#ifdef NOTDEFINED\r\n" +
            "FUNCTION Hidden() AS INT\r\n" +
            "#endif\r\n" +
            "FUNCTION Last() AS INT\r\n" +
            "    RETURN 4\r\n";

        /// <summary>
        /// The raw lex of a whole corpus file with the disabled spans of its full lex re-applied (LexSlice) gives the tokens
        /// and trivia of the full lex.
        /// </summary>
        [Fact]
        public void LexSlice_WithDisabledSpansOfFullLex_EqualsLexFile()
        {
            int withDisabled = 0;
            foreach (var path in Corpus.Files())
            {
                var source = File.ReadAllText(path);
                var options = Corpus.OptionsFor(path);
                var full = XsTokenAdapter.LexFile(source, options, "", out _);
                var spans = DisabledSpans(full);
                if (spans.Count == 0)
                {
                    continue;
                }
                withDisabled++;
                var slice = XsTokenAdapter.LexSlice(source, options, spans);
                Assert.False(slice.IsDefault, path);
                Assert.True(TokenDump(full) == TokenDump(slice), path);
            }
            Assert.True(withDisabled > 0);
        }

        /// <summary>A disabled span that a token crosses cannot be applied: LexSlice returns a default array.</summary>
        [Fact]
        public void LexSlice_SpanCrossesToken_ReturnsDefault()
        {
            const string src = "LOCAL abc := 1\r\n";
            Assert.True(XsTokenAdapter.LexSlice(src, Opt, new[] { new TextSpan(7, 4) }).IsDefault);
            Assert.False(XsTokenAdapter.LexSlice(src, Opt, new[] { new TextSpan(6, 3) }).IsDefault);
        }

        internal static List<TextSpan> DisabledSpans(IEnumerable<XsGreenToken> tokens)
        {
            var spans = new List<TextSpan>();
            int position = 0;
            foreach (var token in tokens)
            {
                foreach (var trivia in TriviaOf(token.LeadingTrivia))
                {
                    if (trivia.RawKind == (int)XsSyntaxKind.DisabledTextTrivia)
                    {
                        spans.Add(new TextSpan(position, trivia.FullWidth));
                    }
                    position += trivia.FullWidth;
                }
                position += token.Text.Length;
                foreach (var trivia in TriviaOf(token.TrailingTrivia))
                {
                    if (trivia.RawKind == (int)XsSyntaxKind.DisabledTextTrivia)
                    {
                        spans.Add(new TextSpan(position, trivia.FullWidth));
                    }
                    position += trivia.FullWidth;
                }
            }
            return spans;
        }

        private static IEnumerable<GreenNode> TriviaOf(GreenNode? list)
        {
            if (list == null)
            {
                yield break;
            }
            if (!list.IsList)
            {
                yield return list;
                yield break;
            }
            for (int i = 0; i < list.SlotCount; i++)
            {
                yield return list.GetSlot(i)!;
            }
        }

        private static string TokenDump(IEnumerable<XsGreenToken> tokens)
        {
            var sb = new StringBuilder();
            foreach (var token in tokens)
            {
                foreach (var trivia in TriviaOf(token.LeadingTrivia))
                {
                    sb.Append((XsSyntaxKind)trivia.RawKind).Append('[').Append(trivia.ToFullString()).Append("] ");
                }
                sb.Append(token.Kind).Append('<').Append(token.Text).Append("> ");
                foreach (var trivia in TriviaOf(token.TrailingTrivia))
                {
                    sb.Append((XsSyntaxKind)trivia.RawKind).Append('[').Append(trivia.ToFullString()).Append("] ");
                }
                sb.Append('\n');
            }
            return sb.ToString();
        }

        [Fact]
        public void Edit_InDisabledText_FullReparse()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(IfdefFunctions), Opt);
            var t1 = Edit(t0, IfdefFunctions.IndexOf("a := 2", StringComparison.Ordinal) + 1, 0, "x");
            Assert.Equal(XsReparseOutcome.PreprocessorTrivia, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Opt);
        }

        [Fact]
        public void Edit_OtherEntity_StaysIncremental()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(IfdefFunctions), Opt);
            var t1 = Edit(t0, IfdefFunctions.IndexOf("b := 4", StringComparison.Ordinal) + 1, 0, "x");
            Assert.True(t1.LastParseWasIncremental);
            Assert.Same(Green(t0.Root.Members[0]), Green(t1.Root.Members[0]));
            AssertEqualsFullParse(t1, Opt);
        }

        /// <summary>The include defines FROMINC: the first function returns 1 only when the include was found.</summary>
        private const string IncludeIfdef =
            "#include \"inc.vh\"\r\n" +
            "FUNCTION A() AS INT\r\n" +
            "#ifdef FROMINC\r\n" +
            "    RETURN 1\r\n" +
            "#else\r\n" +
            "    RETURN 2\r\n" +
            "#endif\r\n" +
            "    RETURN 0\r\n" +     // keeps #endif inside A
            "\r\n" +
            "FUNCTION B() AS INT\r\n" +
            "    RETURN 3\r\n";

        /// <summary>A temporary folder with main.prg (<see cref="IncludeIfdef"/>) and inc.vh; deleted on dispose.</summary>
        private sealed class IncludeFolder : IDisposable
        {
            private readonly string _folder = Path.Combine(Path.GetTempPath(), "xs-incremental-" + Guid.NewGuid().ToString("N"));

            public IncludeFolder()
            {
                Directory.CreateDirectory(_folder);
                Include = Path.Combine(_folder, "inc.vh");
                File.WriteAllText(Include, "#define FROMINC\r\n");
                Main = Path.Combine(_folder, "main.prg");
                File.WriteAllText(Main, IncludeIfdef);
            }

            public string Include { get; }

            public string Main { get; }

            public void Dispose() => Directory.Delete(_folder, true);
        }

        /// <summary>The tree equals a full parse of its text with its path (the include resolves against the path).</summary>
        private static void AssertEqualsFullParseWithPath(XsSyntaxTree tree)
        {
            var full = XsSyntaxTree.ParseText(tree.Text, Opt, tree.Mode, tree.FilePath);
            Assert.Equal(TreeDump.Full(full.Root), TreeDump.Full(tree.Root));
            Assert.Equal(full.IncludeFiles.ToArray(), tree.IncludeFiles.ToArray());
        }

        private static string DisabledText(XsSyntaxTree tree)
            => string.Concat(tree.Root.DescendantTokens().SelectMany(t => t.LeadingTrivia.Concat(t.TrailingTrivia))
                .Where(t => t.Kind() == XsSyntaxKind.DisabledTextTrivia).Select(t => t.ToFullString()));

        /// <summary>An edit that falls back to a full parse passes the path on: the include is found and its #define counts.</summary>
        [Fact]
        public void IncludeFile_SurvivesFullFallback()
        {
            using var folder = new IncludeFolder();
            var t0 = XsSyntaxTree.ParseText(SourceText.From(IncludeIfdef), Opt, XsParseMode.Ide, folder.Main);
            Assert.Contains("RETURN 2", DisabledText(t0), StringComparison.Ordinal);
            // an edit at the end of the disabled "RETURN 2" line falls back
            var t1 = Edit(t0, IncludeIfdef.IndexOf("RETURN 2", StringComparison.Ordinal) + 8, 0, "x");
            Assert.Equal(XsReparseOutcome.PreprocessorTrivia, t1.LastReparseOutcome);
            Assert.Equal(folder.Main, t1.FilePath);
            Assert.Contains("RETURN 2", DisabledText(t1), StringComparison.Ordinal);
            Assert.DoesNotContain("RETURN 1", DisabledText(t1), StringComparison.Ordinal);
            AssertEqualsFullParseWithPath(t1);
        }

        /// <summary>
        /// IncludeFiles survive an incremental reparse (it never changes directive text, so the includes cannot change), also
        /// of an entity whose disabled branch depends on the include, and a fallback to a full parse (the new parse captures them).
        /// </summary>
        [Fact]
        public void IncludeFiles_SurviveIncrementalAndFallback()
        {
            using var folder = new IncludeFolder();
            var t0 = XsSyntaxTree.ParseText(SourceText.From(IncludeIfdef), Opt, XsParseMode.Ide, folder.Main);
            Assert.Contains(folder.Include, t0.IncludeFiles, StringComparer.OrdinalIgnoreCase);

            var t1 = Edit(t0, IncludeIfdef.IndexOf("RETURN 3", StringComparison.Ordinal) + 1, 0, "x");
            Assert.True(t1.LastParseWasIncremental);
            Assert.Equal(t0.IncludeFiles.ToArray(), t1.IncludeFiles.ToArray());
            AssertEqualsFullParseWithPath(t1);

            // the active branch of A (the include defines FROMINC): the disabled "RETURN 2" is re-applied
            var t2 = Edit(t1, IncludeIfdef.IndexOf("RETURN 1", StringComparison.Ordinal) + 1, 0, "x");
            Assert.Equal(XsReparseOutcome.Incremental, t2.LastReparseOutcome);
            Assert.Contains("RETURN 2", DisabledText(t2), StringComparison.Ordinal);
            Assert.Equal(t0.IncludeFiles.ToArray(), t2.IncludeFiles.ToArray());
            AssertEqualsFullParseWithPath(t2);

            // an edit in the disabled branch falls back
            var t3 = Edit(t2, t2.Text.ToString().IndexOf("RETURN 2", StringComparison.Ordinal) + 1, 0, "x");
            Assert.Equal(XsReparseOutcome.PreprocessorTrivia, t3.LastReparseOutcome);
            Assert.Contains(folder.Include, t3.IncludeFiles, StringComparer.OrdinalIgnoreCase);
            AssertEqualsFullParseWithPath(t3);
        }

        /// <summary>
        /// Unchanged directive lines lex the same with and without the preprocessor: an entity with #region or #include in
        /// its leading trivia stays incremental.
        /// </summary>
        [Fact]
        public void Edit_EntityAfterRegionOrInclude_StaysIncremental()
        {
            const string region =
                "FUNCTION A() AS INT\r\n" +
                "    RETURN 1\r\n" +
                "\r\n" +
                "#region Second\r\n" +
                "FUNCTION B() AS INT\r\n" +
                "    LOCAL b := 4 AS INT\r\n" +
                "    RETURN b\r\n" +
                "#endregion\r\n";
            var r0 = XsSyntaxTree.ParseText(SourceText.From(region), Opt);
            var r1 = Edit(r0, region.IndexOf("b := 4", StringComparison.Ordinal) + 1, 0, "x");
            Assert.True(r1.LastParseWasIncremental, r1.LastReparseOutcome.ToString());
            Assert.Same(Green(r0.Root.Members[0]), Green(r1.Root.Members[0]));
            AssertEqualsFullParse(r1, Opt);

            using var folder = new IncludeFolder();
            const string include =
                "#include \"inc.vh\"\r\n" +
                "FUNCTION A() AS INT\r\n" +
                "    LOCAL a := 1 AS INT\r\n" +
                "    RETURN a\r\n";
            var i0 = XsSyntaxTree.ParseText(SourceText.From(include), Opt, XsParseMode.Ide, folder.Main);
            Assert.Contains(folder.Include, i0.IncludeFiles, StringComparer.OrdinalIgnoreCase);
            var i1 = Edit(i0, include.IndexOf("a := 1", StringComparison.Ordinal) + 1, 0, "x");
            Assert.True(i1.LastParseWasIncremental, i1.LastReparseOutcome.ToString());
            AssertEqualsFullParseWithPath(i1);
        }

        /// <summary>
        /// A comment edit outside the directive lines hides or reveals one: the directives of the relexed range differ from
        /// the old ones, the preprocessor would exclude different code, so the file is parsed in full.
        /// </summary>
        [Fact]
        public void Edit_EndsCommentHidingDirective_FullReparse()
        {
            // hide: opening a comment that runs to the "*/" in a line comment hides "#define ON", so B returns 2
            const string hide =
                "FUNCTION A() AS INT\r\n" +
                "    LOCAL a := 1 AS INT\r\n" +
                "#define ON\r\n" +
                "    a := 2 // end */\r\n" +
                "    RETURN a\r\n" +
                "\r\n" +
                "FUNCTION B() AS INT\r\n" +
                "#ifdef ON\r\n" +
                "    RETURN 1\r\n" +
                "#endif\r\n" +
                "    RETURN 2\r\n";
            var h0 = XsSyntaxTree.ParseText(SourceText.From(hide), Opt);
            var h1 = Edit(h0, hide.IndexOf(" AS INT\r\n#define", StringComparison.Ordinal) + 7, 0, " /*");
            Assert.Equal(XsReparseOutcome.DirectiveLinesChanged, h1.LastReparseOutcome);
            Assert.Contains("RETURN 1", DisabledText(h1), StringComparison.Ordinal);
            AssertEqualsFullParse(h1, Opt);

            // reveal: deleting "/*" makes "#ifdef NOTDEFINED" active, the lines up to #endif become disabled text
            const string reveal =
                "FUNCTION A() AS INT\r\n" +
                "    LOCAL a := 1 AS INT /*\r\n" +
                "#ifdef NOTDEFINED\r\n" +
                "    */\r\n" +
                "    a := 2\r\n" +
                "#endif\r\n" +
                "    RETURN a\r\n";
            var v0 = XsSyntaxTree.ParseText(SourceText.From(reveal), Opt);
            var v1 = Edit(v0, reveal.IndexOf("/*", StringComparison.Ordinal), 2, "");
            Assert.Equal(XsReparseOutcome.DirectiveLinesChanged, v1.LastReparseOutcome);
            Assert.Contains("a := 2", DisabledText(v1), StringComparison.Ordinal);
            AssertEqualsFullParse(v1, Opt);
        }

        /// <summary>
        /// A ends right before an excluded #ifdef block (the leading trivia of B): the disabled region of the lookahead behind
        /// A is re-applied (shifted by the edit), so an edit in A stays incremental.
        /// </summary>
        [Fact]
        public void Edit_InEntityEndingWithDisabledBranch_StaysIncremental()
        {
            const string src =
                "FUNCTION A() AS INT\r\n" +
                "    LOCAL a := 1 AS INT\r\n" +
                "    RETURN a\r\n" +
                "#ifdef NOTDEFINED\r\n" +
                "    a := 2\r\n" +
                "    RETURN a\r\n" +
                "#endif\r\n" +
                "FUNCTION B() AS INT\r\n" +
                "    RETURN 2\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            var t1 = Edit(t0, src.IndexOf("a := 1", StringComparison.Ordinal) + 1, 0, "x");
            Assert.Equal(XsReparseOutcome.Incremental, t1.LastReparseOutcome);
            Assert.Same(Green(t0.Root.Members[1]), Green(t1.Root.Members[1]));
            AssertEqualsFullParse(t1, Opt);
        }

        [Fact]
        public void Incremental_EditBreaksEntityKeyword_ReparsesTwoEntities()
        {
            // "METHOD Two" -> "METHODx Two": the line no longer starts an entity, so the first method's body grows;
            // the first two entities are re-parsed, the third is reused
            var t0 = XsSyntaxTree.ParseText(SourceText.From(ThreeMethods), Opt);
            var t1 = Edit(t0, ThreeMethods.IndexOf("METHOD Two", StringComparison.Ordinal) + 6, 0, "x");
            Assert.Equal(XsReparseOutcome.IncrementalRange, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Opt);
            Assert.Equal(2, t1.Root.Members.Count);
            Assert.Same(Green(t0.Root.Members[2]), Green(t1.Root.Members[1]));
        }

        [Fact]
        public void Incremental_LineContinuationAtEntityEnd_FallsBackAndEqualsFullParse()
        {
            // "RETURN a ;" continues the statement into the next entity's first line
            var t0 = XsSyntaxTree.ParseText(SourceText.From(ThreeMethods), Opt);
            var t1 = Edit(t0, ThreeMethods.IndexOf("RETURN a", StringComparison.Ordinal) + 8, 0, " ;");
            AssertEqualsFullParse(t1, Opt);
        }

        [Fact]
        public void Incremental_EditSplitsEntity_ReparsesEntityIntoTwo()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(ThreeMethods), Opt);
            var t1 = Edit(t0, ThreeMethods.IndexOf("    RETURN a", StringComparison.Ordinal), 0, "FUNCTION Mid() AS INT\r\n");
            Assert.Equal(XsReparseOutcome.Incremental, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Opt);
            Assert.Equal(4, t1.Root.Members.Count);
            Assert.Same(Green(t0.Root.Members[0]), Green(t1.Root.Members[0]));
            Assert.Same(Green(t0.Root.Members[2]), Green(t1.Root.Members[3]));
        }

        [Fact]
        public void Incremental_EditInEntityHeader_StaysIncremental()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(ThreeMethods), Opt);
            var t1 = Edit(t0, ThreeMethods.IndexOf("Two()", StringComparison.Ordinal) + 3, 0, "x");
            Assert.True(t1.LastParseWasIncremental);
            AssertEqualsFullParse(t1, Opt);
        }

        [Fact]
        public void Incremental_ClassLosesEndClass_FallsBackAndEqualsFullParse()
        {
            // without END CLASS the class swallows the following METHOD, so the class cannot be re-parsed alone
            var src = "CLASS Foo\r\nEXPORT a AS INT\r\nEND CLASS\r\nMETHOD M() AS VOID CLASS Foo\r\nRETURN\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            var t1 = Edit(t0, src.IndexOf("END CLASS", StringComparison.Ordinal), 3, "");
            AssertEqualsFullParse(t1, Opt);
            Assert.Single(t1.Root.Members);
        }

        [Fact]
        public void Incremental_ChainOfEdits_EqualsFullParse()
        {
            var tree = XsSyntaxTree.ParseText(SourceText.From(ThreeMethods), Opt);
            int pos = PosInSecondBody;
            foreach (var ch in "x + 1")
            {
                tree = Edit(tree, pos++, 0, ch.ToString());
                Assert.True(tree.LastParseWasIncremental);
                AssertEqualsFullParse(tree, Opt);
            }
        }

        /// <summary>
        /// Edits that change how lines far in front of them read: whether an IF(cond, a, b) is a block depends on the END lines behind it,
        /// and a ';' in front of a statement is trivia. Each edit is made, compared and undone.
        /// </summary>
        [Theory]
        [InlineData("VO")]
        [InlineData("FoxPro")]
        public void Incremental_ConditionalCallAndSemicolon_EqualsFullParse(string dialect)
        {
            const string Function = "FUNCTION One(c)\r\nIF(c, a(), b())\r\nx()\r\nIF c\r\nIF(c, a(), b())\r\ny()\r\nENDIF\r\nRETURN 1\r\n";
            const string Class = "CLASS K\r\nMETHOD M(c)\r\nIF(c, a(), )\r\nTRY\r\nIF(c, a(), b())\r\nx()\r\nCATCH\r\nx()\r\nEND TRY\r\nRETURN 1\r\n"
                + "PROPERTY P AS INT\r\nGET\r\nIF(c, a(), b())\r\nRETURN 1\r\nEND GET\r\nEND PROPERTY\r\nEND CLASS\r\n";
            const string Source = Function + Class + "FUNCTION Two(c)\r\n; x()\r\nRETURN 2\r\n";
            string[] inserts = { "ENDIF\r\n", "END\r\n", "IF(c, a(), b())\r\n", "IF c\r\n", "ELSE\r\n", ";", "; x()\r\n", ";;\r\n", "FUNCTION New(c)\r\n", "IF(c, G<INT,STRING>(1), b())\r\n" };
            var options = XSharp.Syntax.Shared.LexParity.OptionsFor(dialect, null, noStdDef: false);
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var tree = XsSyntaxTree.ParseText(SourceText.From(Source), options, mode);
                for (int line = 0; line < tree.Text.Lines.Count - 1; line++)
                {
                    var at = tree.Text.Lines[line];
                    foreach (var insert in inserts)
                    {
                        var changed = Edit(tree, at.Start, 0, insert);
                        AssertEqualsFullParse(changed, options);
                        AssertEqualsFullParse(Edit(changed, at.Start, insert.Length, ""), options);
                    }
                    var without = Edit(tree, at.Start, at.EndIncludingLineBreak - at.Start, "");
                    AssertEqualsFullParse(without, options);
                    AssertEqualsFullParse(Edit(without, at.Start, 0, tree.Text.ToString(at.SpanIncludingLineBreak)), options);
                }
            }
        }

        [Fact]
        public void Incremental_NoChange_ReusesRoot()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(ThreeMethods), Opt);
            var t1 = (XsSyntaxTree)t0.WithChangedText(t0.Text.WithChanges());
            Assert.True(t1.LastParseWasIncremental);
            Assert.Same(Green(t0.Root), Green(t1.Root));
        }

        [Fact]
        public void Incremental_MultipleChanges_FallsBackToFullParse()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(ThreeMethods), Opt);
            var newText = t0.Text.WithChanges(
                new TextChange(new TextSpan(1, 0), "x"),
                new TextChange(new TextSpan(PosInSecondBody, 0), "y"));
            var t1 = (XsSyntaxTree)t0.WithChangedText(newText);
            Assert.False(t1.LastParseWasIncremental);
            Assert.Equal(XsReparseOutcome.MultipleChanges, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Opt);
        }

        private const string ClassFile =
            "FUNCTION Before() AS INT\r\n" +
            "    RETURN 0\r\n" +
            "\r\n" +
            "CLASS Foo\r\n" +
            "    EXPORT a AS INT\r\n" +
            "    METHOD M1() AS INT\r\n" +
            "        RETURN 1\r\n" +
            "\r\n" +
            "    METHOD M2() AS INT\r\n" +
            "        LOCAL b := 2 AS INT\r\n" +
            "        RETURN b\r\n" +
            "\r\n" +
            "    METHOD M3() AS INT\r\n" +
            "        RETURN 3\r\n" +
            "END CLASS\r\n" +
            "FUNCTION After() AS INT\r\n" +
            "    RETURN 9\r\n";

        private static TypeDeclarationSyntax Class(XsSyntaxTree tree) => Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[1]);

        [Fact]
        public void Incremental_TypeCharInClassMethodBody_ReusesOtherMembersAndEntities()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(ClassFile), Opt);
            var t1 = Edit(t0, ClassFile.IndexOf("b := 2", StringComparison.Ordinal) + 1, 0, "x");
            Assert.True(t1.LastParseWasIncremental);
            Assert.Equal(XsReparseOutcome.IncrementalMember, t1.LastReparseOutcome);
            Assert.Same(Green(t0.Root.Members[0]), Green(t1.Root.Members[0]));
            Assert.Same(Green(t0.Root.Members[2]), Green(t1.Root.Members[2]));
            Assert.NotSame(Green(Class(t0)), Green(Class(t1)));
            Assert.Equal(4, Class(t1).Members.Count);
            Assert.Same(Green(Class(t0).Members[0]), Green(Class(t1).Members[0]));
            Assert.Same(Green(Class(t0).Members[1]), Green(Class(t1).Members[1]));
            Assert.NotSame(Green(Class(t0).Members[2]), Green(Class(t1).Members[2]));
            Assert.Same(Green(Class(t0).Members[3]), Green(Class(t1).Members[3]));
            Assert.Same(Class(t0).End!.Green, Class(t1).End!.Green);
            AssertEqualsFullParse(t1, Opt);
        }

        [Fact]
        public void Incremental_EditInFirstClassMember_IsClassMemberIncremental()
        {
            // the token before the first member is the EOS of the class header
            var t0 = XsSyntaxTree.ParseText(SourceText.From(ClassFile), Opt);
            var t1 = Edit(t0, ClassFile.IndexOf("a AS INT", StringComparison.Ordinal) + 1, 0, "b");
            Assert.Equal(XsReparseOutcome.IncrementalMember, t1.LastReparseOutcome);
            Assert.Same(Green(Class(t0).Members[1]), Green(Class(t1).Members[1]));
            AssertEqualsFullParse(t1, Opt);
        }

        [Fact]
        public void Incremental_EditInLastClassMember_IsClassMemberIncremental()
        {
            // the lookahead behind the last member is the END CLASS line
            var t0 = XsSyntaxTree.ParseText(SourceText.From(ClassFile), Opt);
            var t1 = Edit(t0, ClassFile.IndexOf("RETURN 3", StringComparison.Ordinal) + 7, 1, "42");
            Assert.Equal(XsReparseOutcome.IncrementalMember, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Opt);
        }

        [Fact]
        public void Incremental_RemoveEndClass_EqualsFullParse()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(ClassFile), Opt);
            var t1 = Edit(t0, ClassFile.IndexOf("END CLASS", StringComparison.Ordinal), "END CLASS\r\n".Length, "");
            Assert.NotEqual(XsReparseOutcome.IncrementalMember, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Opt);
        }

        [Fact]
        public void Incremental_AddEndClassBeforeMember_EqualsFullParse()
        {
            // END CLASS before M3: M3 leaves the class and becomes a top-level method
            var t0 = XsSyntaxTree.ParseText(SourceText.From(ClassFile), Opt);
            var t1 = Edit(t0, ClassFile.IndexOf("    METHOD M3", StringComparison.Ordinal), 0, "END CLASS\r\n");
            Assert.NotEqual(XsReparseOutcome.IncrementalMember, t1.LastReparseOutcome);
            Assert.NotEqual(XsReparseOutcome.IncrementalMemberRange, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Opt);
            Assert.Equal(3, Class(t1).Members.Count);
        }

        [Fact]
        public void Incremental_ClassMemberSplitInTwo_ReparsesMemberIntoTwo()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(ClassFile), Opt);
            var t1 = Edit(t0, ClassFile.IndexOf("        RETURN b", StringComparison.Ordinal), 0, "    METHOD Mid() AS VOID\r\n");
            Assert.Equal(XsReparseOutcome.IncrementalMember, t1.LastReparseOutcome);     // one member re-parsed into two
            Assert.Same(Green(Class(t0).Members[3]), Green(Class(t1).Members[4]));
            Assert.Same(Green(t0.Root.Members[0]), Green(t1.Root.Members[0]));
            Assert.Same(Green(t0.Root.Members[2]), Green(t1.Root.Members[2]));
            Assert.Equal(5, Class(t1).Members.Count);
            AssertEqualsFullParse(t1, Opt);
        }

        [Fact]
        public void Incremental_VoClassWithoutEndClass_MemberEdit_EqualsFullParse()
        {
            var src = "CLASS Foo\r\nMETHOD M() AS VOID\r\nLOCAL x AS INT\r\nRETURN\r\nMETHOD N() AS VOID\r\nRETURN\r\nFUNCTION F() AS INT\r\nRETURN 1\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            var t1 = Edit(t0, src.IndexOf("x AS INT", StringComparison.Ordinal) + 1, 0, "y");
            Assert.Equal(XsReparseOutcome.IncrementalMember, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Opt);
            // typing in the last member: the lookahead behind it is the FUNCTION that ends the class
            var t2 = Edit(t1, t1.Text.ToString().IndexOf("RETURN\r\nFUNCTION", StringComparison.Ordinal), 0, "x := 1\r\n");
            Assert.Equal(XsReparseOutcome.IncrementalMember, t2.LastReparseOutcome);
            AssertEqualsFullParse(t2, Opt);
        }

        private const string VoClasses =
            "CLASS A\r\nEXPORT x\r\nMETHOD MA() CLASS A\r\nRETURN SELF\r\n" +
            "CLASS B\r\nEXPORT y\r\nMETHOD MB() CLASS B\r\nLOCAL n AS INT\r\nRETURN SELF\r\n" +
            "CLASS C\r\nEXPORT z\r\nMETHOD MC() CLASS C\r\nRETURN SELF\r\n";

        /// <summary>Nested types: edits in END-less VO classes stay incremental; the nested-type scan answer comes from the old tree.</summary>
        [Fact]
        public void Incremental_VoClassesWithoutEnd_StayIncremental()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(VoClasses), Opt);
            Assert.Equal(3, t0.Root.Members.Count);
            var t1 = Edit(t0, VoClasses.IndexOf("n AS INT", StringComparison.Ordinal) + 1, 0, "m");
            Assert.Equal(XsReparseOutcome.IncrementalMember, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Opt);
            // a header edit re-parses class B as a whole; its scan (it ends at CLASS C) is preset from the old tree
            var t2 = Edit(t1, t1.Text.ToString().IndexOf("CLASS B", StringComparison.Ordinal) + 7, 0, "x");
            Assert.True(t2.LastParseWasIncremental, t2.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t2, Opt);
        }

        /// <summary>Edits that move the END line of a type outside the range: equal to a full parse (they fall back).</summary>
        [Theory]
        [InlineData("insert END CLASS")]
        [InlineData("delete END CLASS")]
        [InlineData("type CLASS line")]
        [InlineData("FUNCTION to METHOD")]
        public void Incremental_NestedTypeEndMoves_EqualsFullParse(string what)
        {
            const string withEnd = "CLASS A\r\nEXPORT x\r\nCLASS B\r\nEXPORT y\r\nEND CLASS\r\nEND CLASS\r\nFUNCTION F()\r\nRETURN NIL\r\n";
            const string open = "CLASS A\r\nEXPORT x\r\nCLASS B\r\nEXPORT y\r\nEND CLASS\r\nFUNCTION F()\r\nRETURN NIL\r\nEND CLASS\r\n";
            XsSyntaxTree t1;
            switch (what)
            {
                case "insert END CLASS":
                    {
                        var src = withEnd.Replace("END CLASS\r\nEND CLASS\r\n", "END CLASS\r\n");
                        var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
                        t1 = Edit(t0, src.IndexOf("FUNCTION", StringComparison.Ordinal), 0, "END CLASS\r\n");
                        Assert.Equal(XsSyntaxKind.ClassDeclaration, ((TypeDeclarationSyntax)t1.Root.Members[0]).Members[1].Kind());
                        break;
                    }
                case "delete END CLASS":
                    {
                        var t0 = XsSyntaxTree.ParseText(SourceText.From(withEnd), Opt);
                        t1 = Edit(t0, withEnd.IndexOf("END CLASS\r\nFUNCTION", StringComparison.Ordinal), "END CLASS\r\n".Length, "");
                        break;
                    }
                case "type CLASS line":
                    {
                        var t0 = XsSyntaxTree.ParseText(SourceText.From(withEnd), Opt);
                        int pos = withEnd.IndexOf("EXPORT y", StringComparison.Ordinal);
                        t1 = t0;
                        foreach (var ch in "CLASS N\r\n")
                        {
                            t1 = Edit(t1, pos++, 0, ch.ToString());
                            AssertEqualsFullParse(t1, Opt);
                        }
                        break;
                    }
                default:
                    {
                        var t0 = XsSyntaxTree.ParseText(SourceText.From(open), Opt);
                        int pos = open.IndexOf("FUNCTION F", StringComparison.Ordinal);
                        t1 = Edit(t0, pos, "FUNCTION".Length, "METHOD");
                        Assert.Single(t1.Root.Members);
                        break;
                    }
            }
            AssertEqualsFullParse(t1, Opt);
        }

        private const string ClassWithEnum =
            "CLASS A\r\nEXPORT x\r\nENUM E\r\nOne\r\nTwo := 2\r\nEND ENUM\r\nEXPORT y\r\nEND CLASS\r\n" +
            "CLASS B\r\nEXPORT z\r\nENUM K\r\nThree\r\nEND\r\nMETHOD MB() CLASS B\r\nRETURN SELF\r\nFUNCTION F()\r\nRETURN NIL\r\n";

        /// <summary>
        /// Edits that change where an enum ends (its END line, a line that ends it, the END CLASS around it) or only a member of
        /// it: equal to a full parse. The nested-type scan skips enum bodies as the parse reads them (XsLanguageParser.SkipEnumBody).
        /// </summary>
        [Theory]
        [InlineData("delete END ENUM")]
        [InlineData("delete END")]
        [InlineData("type END CLASS in the enum")]
        [InlineData("delete END CLASS")]
        [InlineData("edit a member")]
        public void Incremental_EnumEdits_EqualsFullParse(string what)
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(ClassWithEnum), Opt);
            Assert.Equal(XsSyntaxKind.EnumDeclaration, ((TypeDeclarationSyntax)t0.Root.Members[0]).Members[1].Kind());
            Assert.Equal(XsSyntaxKind.EnumDeclaration, t0.Root.Members[2].Kind());     // ENUM K ends the END-less class B
            XsSyntaxTree t1;
            switch (what)
            {
                case "delete END ENUM":
                    t1 = Edit(t0, ClassWithEnum.IndexOf("END ENUM", StringComparison.Ordinal), "END ENUM\r\n".Length, "");
                    break;
                case "delete END":
                    t1 = Edit(t0, ClassWithEnum.IndexOf("END\r\nMETHOD", StringComparison.Ordinal), "END\r\n".Length, "");
                    break;
                case "type END CLASS in the enum":
                    {
                        int pos = ClassWithEnum.IndexOf("Two", StringComparison.Ordinal);
                        t1 = t0;
                        foreach (var ch in "END CLASS\r\n")
                        {
                            t1 = Edit(t1, pos++, 0, ch.ToString());
                            AssertEqualsFullParse(t1, Opt);
                        }
                        break;
                    }
                case "delete END CLASS":
                    t1 = Edit(t0, ClassWithEnum.IndexOf("END CLASS", StringComparison.Ordinal), "END CLASS\r\n".Length, "");
                    break;
                default:
                    t1 = Edit(t0, ClassWithEnum.IndexOf("One", StringComparison.Ordinal) + 3, 0, "x");
                    Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
                    break;
            }
            AssertEqualsFullParse(t1, Opt);
        }

        /// <summary>A '\n' typed right behind a lone '\r' at an entity start joins the line break before the range: no reparse from there.</summary>
        [Fact]
        public void Incremental_LfAfterLoneCr_EqualsFullParse()
        {
            var src = "FUNCTION F()\r\nRETURN 1\rFUNCTION G()\r\nRETURN 2\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            var t1 = Edit(t0, src.IndexOf("FUNCTION G", StringComparison.Ordinal), 0, "\n");
            Assert.Equal(XsReparseOutcome.NotAtLineStart, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Opt);
        }

        // -------------------------------------------------------------------------------------------------------------
        // members of containers (namespaces, types, enums) at any nesting depth
        // -------------------------------------------------------------------------------------------------------------

        private const string NamespaceBody =
            "    FUNCTION Before() AS INT\r\n" +
            "        RETURN 0\r\n" +
            "\r\n" +
            "    CLASS Foo\r\n" +
            "        EXPORT a AS INT\r\n" +
            "        METHOD M1() AS INT\r\n" +
            "            LOCAL b := 2 AS INT\r\n" +
            "            RETURN b\r\n" +
            "        METHOD M2() AS INT\r\n" +
            "            RETURN 3\r\n" +
            "    END CLASS\r\n" +
            "    ENUM Color\r\n" +
            "        Red\r\n" +
            "        Green := 2\r\n" +
            "        Blue\r\n" +
            "    END ENUM\r\n" +
            "    CLASS Outer\r\n" +
            "        EXPORT o AS INT\r\n" +
            "        CLASS Inner\r\n" +
            "            METHOD MI() AS INT\r\n" +
            "                LOCAL c := 1 AS INT\r\n" +
            "                RETURN c\r\n" +
            "            METHOD MJ() AS INT\r\n" +
            "                RETURN 7\r\n" +
            "        END CLASS\r\n" +
            "        METHOD MO() AS VOID\r\n" +
            "            RETURN\r\n" +
            "    END CLASS\r\n" +
            "    INTERFACE IFoo\r\n" +
            "        METHOD Bar() AS INT\r\n" +
            "        METHOD Baz(x AS INT) AS VOID\r\n" +
            "    END INTERFACE\r\n" +
            "    STRUCTURE Pt\r\n" +
            "        EXPORT x AS INT\r\n" +
            "        EXPORT y AS INT\r\n" +
            "    END STRUCTURE\r\n" +
            "    CLASS Gen<T> INHERIT Base IMPLEMENTS IFoo WHERE T IS CLASS\r\n" +
            "        METHOD Bar() AS INT\r\n" +
            "            RETURN 1\r\n" +
            "    END CLASS\r\n";

        /// <summary>A BEGIN NAMESPACE file with END NAMESPACE, followed by a function.</summary>
        private const string NamespaceFile =
            "USING System\r\n" +
            "BEGIN NAMESPACE Ns\r\n" + NamespaceBody + "END NAMESPACE\r\n" +
            "FUNCTION After() AS INT\r\n" +
            "    RETURN 9\r\n";

        /// <summary>The same members in a file-wide NAMESPACE (no END line: the members run to the end of the file).</summary>
        private const string FileScopedNamespaceFile = "USING System\r\nNAMESPACE Ns\r\n" + NamespaceBody;

        private static NamespaceDeclarationSyntax Namespace(XsSyntaxTree tree) => Assert.IsType<NamespaceDeclarationSyntax>(tree.Root.Members[1]);

        private static MemberDeclarationSyntax NsMember(XsSyntaxTree tree, int index) => Namespace(tree).Members[index];

        /// <summary>
        /// Edits a member of the source and asserts that the reparse stayed incremental at member level (IncrementalMember),
        /// equals a full parse and reused the top-level entities and namespace members around the edited one.
        /// </summary>
        private static XsSyntaxTree AssertMemberEdit(string source, string anchor, int offset, int delete, string insert, int namespaceMember)
            => AssertMemberEdit(source, anchor, offset, delete, insert, namespaceMember, out _);

        private static XsSyntaxTree AssertMemberEdit(string source, string anchor, int offset, int delete, string insert, int namespaceMember, out XsSyntaxTree t0)
        {
            t0 = XsSyntaxTree.ParseText(SourceText.From(source), Opt);
            Assert.Empty(t0.GetParseDiagnostics());
            var t1 = Edit(t0, source.IndexOf(anchor, StringComparison.Ordinal) + offset, delete, insert);
            AssertEqualsFullParse(t1, Opt);
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
            Assert.Equal(XsReparseOutcome.IncrementalMember, t1.LastReparseOutcome);
            // the innermost container re-parsed the member (not a container further out the whole inner container)
            Assert.Equal(XsReparseOutcome.IncrementalMember, t1.LastMemberOutcome);
            Assert.Same(Green(t0.Root.Members[0]), Green(t1.Root.Members[0]));
            for (int i = 0; i < Namespace(t0).Members.Count; i++)
            {
                if (i != namespaceMember)
                {
                    Assert.Same(Green(NsMember(t0, i)), Green(NsMember(t1, i)));
                }
            }
            Assert.NotSame(Green(NsMember(t0, namespaceMember)), Green(NsMember(t1, namespaceMember)));
            return t1;
        }

        /// <summary>An edit in a method of a class in a namespace re-parses that method only.</summary>
        [Theory]
        [InlineData(false)]
        [InlineData(true)]
        public void Edit_MethodInClassInNamespace(bool fileScoped)
        {
            var source = fileScoped ? FileScopedNamespaceFile : NamespaceFile;
            var t1 = AssertMemberEdit(source, "b := 2", 1, 0, "x", 1, out var t0);
            var foo0 = Assert.IsType<TypeDeclarationSyntax>(NsMember(t0, 1));
            var foo1 = Assert.IsType<TypeDeclarationSyntax>(NsMember(t1, 1));
            Assert.Same(Green(foo0.Members[0]), Green(foo1.Members[0]));
            Assert.NotSame(Green(foo0.Members[1]), Green(foo1.Members[1]));
            Assert.Same(Green(foo0.Members[2]), Green(foo1.Members[2]));
            Assert.Same(foo0.End!.Green, foo1.End!.Green);
            if (!fileScoped)
            {
                Assert.Same(Green(t0.Root.Members[2]), Green(t1.Root.Members[2]));
                Assert.Same(Namespace(t0).End!.Green, Namespace(t1).End!.Green);
            }
            // a function directly in the namespace, and its last line (the lookahead is the CLASS line)
            AssertMemberEdit(source, "RETURN 0", 7, 1, "42", 0);
        }

        [Fact]
        public void Edit_MemberInNestedClass()
        {
            var t1 = AssertMemberEdit(NamespaceFile, "c := 1", 1, 0, "x", 3, out var t0);
            var outer0 = Assert.IsType<TypeDeclarationSyntax>(NsMember(t0, 3));
            var outer1 = Assert.IsType<TypeDeclarationSyntax>(NsMember(t1, 3));
            Assert.Same(Green(outer0.Members[0]), Green(outer1.Members[0]));
            Assert.Same(Green(outer0.Members[2]), Green(outer1.Members[2]));
            var inner0 = Assert.IsType<TypeDeclarationSyntax>(outer0.Members[1]);
            var inner1 = Assert.IsType<TypeDeclarationSyntax>(outer1.Members[1]);
            Assert.NotSame(Green(inner0.Members[0]), Green(inner1.Members[0]));
            Assert.Same(Green(inner0.Members[1]), Green(inner1.Members[1]));
            // the last member of the nested class: the lookahead behind it is the END CLASS of the nested class
            AssertMemberEdit(NamespaceFile, "RETURN 7", 7, 1, "70", 3);
            // a member of the outer class behind the nested class
            AssertMemberEdit(NamespaceFile, "METHOD MO", 8, 0, "x", 3);
            // the header of the nested class: no member of Inner holds the change (NoContainingEntity in the innermost
            // container), so Outer re-parses Inner as its member
            var t2 = Edit(t0, NamespaceFile.IndexOf("CLASS Inner", StringComparison.Ordinal) + "CLASS Inner".Length, 0, "x");
            AssertEqualsFullParse(t2, Opt);
            Assert.Equal(XsReparseOutcome.IncrementalMember, t2.LastReparseOutcome);
            Assert.Equal(XsReparseOutcome.NoContainingEntity, t2.LastMemberOutcome);
            var outer2 = Assert.IsType<TypeDeclarationSyntax>(NsMember(t2, 3));
            Assert.Equal("Innerx", Assert.IsType<TypeDeclarationSyntax>(outer2.Members[1]).Identifier.Text);
            Assert.Same(Green(outer0.Members[0]), Green(outer2.Members[0]));
            Assert.Same(Green(outer0.Members[2]), Green(outer2.Members[2]));
            Assert.Same(outer0.End!.Green, outer2.End!.Green);
        }

        [Fact]
        public void Edit_EnumMemberValue()
        {
            var t1 = AssertMemberEdit(NamespaceFile, "Green := 2", 9, 1, "42", 2, out var t0);
            var enum0 = Assert.IsType<EnumDeclarationSyntax>(NsMember(t0, 2));
            var enum1 = Assert.IsType<EnumDeclarationSyntax>(NsMember(t1, 2));
            Assert.Same(Green(enum0.Members[0]), Green(enum1.Members[0]));
            Assert.NotSame(Green(enum0.Members[1]), Green(enum1.Members[1]));
            Assert.Same(Green(enum0.Members[2]), Green(enum1.Members[2]));
            Assert.Same(enum0.End!.Green, enum1.End!.Green);
            // the last member, the lookahead is END ENUM; a member name
            AssertMemberEdit(NamespaceFile, "Blue", 4, 0, "x", 2);
            // a top-level enum behind a VO class without END CLASS (ENUM K ends the class; a scan from B crosses K): an edit
            // that keeps the token kinds of the member line stays in the enum
            var c0 = XsSyntaxTree.ParseText(SourceText.From(ClassWithEnum), Opt);
            var t2 = Edit(c0, ClassWithEnum.IndexOf("Three", StringComparison.Ordinal) + 5, 0, "x");
            AssertEqualsFullParse(t2, Opt);
            Assert.Equal(XsReparseOutcome.IncrementalMember, t2.LastReparseOutcome);
            Assert.Equal(XsReparseOutcome.IncrementalMember, t2.LastMemberOutcome);
            var k0 = Assert.IsType<EnumDeclarationSyntax>(c0.Root.Members[2]);
            var k2 = Assert.IsType<EnumDeclarationSyntax>(t2.Root.Members[2]);
            Assert.NotSame(Green(k0.Members[0]), Green(k2.Members[0]));      // K has one member, Three
            Assert.Same(k0.End!.Green, k2.End!.Green);
            for (int i = 0; i < c0.Root.Members.Count; i++)
            {
                if (i != 2)
                {
                    Assert.Same(Green(c0.Root.Members[i]), Green(t2.Root.Members[i]));
                }
            }
            // ... one that changes them in the first member falls back to the enum as a whole (EntityStartChanged, no previous member)
            var t2b = Edit(XsSyntaxTree.ParseText(SourceText.From(ClassWithEnum), Opt), ClassWithEnum.IndexOf("Three", StringComparison.Ordinal) + 5, 0, " := 3");
            AssertEqualsFullParse(t2b, Opt);
            Assert.Equal(XsReparseOutcome.EntityStartChanged, t2b.LastMemberOutcome);
            Assert.True(t2b.LastParseWasIncremental, t2b.LastReparseOutcome.ToString());
            // the nested enum of class A in ClassWithEnum
            var t3 = Edit(c0, ClassWithEnum.IndexOf("Two := 2", StringComparison.Ordinal) + 7, 1, "22");
            AssertEqualsFullParse(t3, Opt);
            Assert.Equal(XsReparseOutcome.IncrementalMember, t3.LastReparseOutcome);
            Assert.Equal(XsReparseOutcome.IncrementalMember, t3.LastMemberOutcome);
            var e0 = Assert.IsType<EnumDeclarationSyntax>(Assert.IsType<TypeDeclarationSyntax>(c0.Root.Members[0]).Members[1]);
            var e3 = Assert.IsType<EnumDeclarationSyntax>(Assert.IsType<TypeDeclarationSyntax>(t3.Root.Members[0]).Members[1]);
            Assert.Same(Green(e0.Members[0]), Green(e3.Members[0]));
            Assert.NotSame(Green(e0.Members[1]), Green(e3.Members[1]));
            Assert.Same(e0.End!.Green, e3.End!.Green);
        }

        [Fact]
        public void Edit_InterfaceMember()
        {
            AssertMemberEdit(NamespaceFile, "Baz(x AS INT)", 5, 0, "y", 4);
            AssertMemberEdit(NamespaceFile, "METHOD Bar() AS INT\r\n        METHOD Baz", 10, 0, "x", 4);
        }

        [Fact]
        public void Edit_StructureMember()
        {
            AssertMemberEdit(NamespaceFile, "EXPORT y AS INT", 8, 0, "y", 5);
        }

        [Fact]
        public void Edit_GenericClassWithImplementsAndWhereMember()
        {
            AssertMemberEdit(NamespaceFile, "RETURN 1", 7, 1, "12", 6);
        }

        /// <summary>
        /// END NAMESPACE typed into a method body, character by character: every step equals a full parse (the namespace loop
        /// ends inside the range, so those edits fall back; the others may stay incremental).
        /// </summary>
        [Fact]
        public void Edit_TypingEndNamespace_FallsBackOrMatchesFull()
        {
            foreach (var source in new[] { NamespaceFile, FileScopedNamespaceFile })
            {
                var t = XsSyntaxTree.ParseText(SourceText.From(source), Opt);
                int pos = source.IndexOf("            RETURN b", StringComparison.Ordinal);
                foreach (var ch in "END NAMESPACE\r\n")
                {
                    t = Edit(t, pos++, 0, ch.ToString());
                    AssertEqualsFullParse(t, Opt);
                }
                // and in an enum member, and between two namespace members
                t = XsSyntaxTree.ParseText(SourceText.From(source), Opt);
                pos = source.IndexOf("        Blue", StringComparison.Ordinal);
                foreach (var ch in "END NAMESPACE\r\n")
                {
                    t = Edit(t, pos++, 0, ch.ToString());
                    AssertEqualsFullParse(t, Opt);
                }
                t = XsSyntaxTree.ParseText(SourceText.From(source), Opt);
                t = Edit(t, source.IndexOf("    INTERFACE IFoo", StringComparison.Ordinal), 0, "END NAMESPACE\r\n");
                AssertEqualsFullParse(t, Opt);
                Assert.NotEqual(XsReparseOutcome.IncrementalMember, t.LastReparseOutcome);
            }
        }

        /// <summary>
        /// An edit in a member of an END-less VO class that gives the class its END line changes the nested-type scan (where the
        /// class ends): the member attempt and the top-level attempt (an END-less class A lies in front) fall back with TypeScanChanged.
        /// </summary>
        [Fact]
        public void Edit_ChangesTypeEnd_TypeScanChanged()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(VoClasses), Opt);
            var t1 = Edit(t0, VoClasses.IndexOf("RETURN SELF\r\nCLASS C", StringComparison.Ordinal), 0, "END CLASS\r\n");
            Assert.Equal(XsReparseOutcome.TypeScanChanged, t1.LastReparseOutcome);
            Assert.Equal(XsReparseOutcome.TypeScanChanged, t1.LastMemberOutcome);
            AssertEqualsFullParse(t1, Opt);
        }

        /// <summary>
        /// END CLASS and END RECORD close a class alike (XsLanguageParser.TypeScanEvents normalises them): swapping one for the
        /// other in a nested type is no change of the scan and stays incremental.
        /// </summary>
        [Fact]
        public void Edit_EndClassToEndRecord_StaysIncremental()
        {
            const string src = "CLASS A\r\nEXPORT x\r\nCLASS B\r\nEXPORT y\r\nEND CLASS\r\nMETHOD M() AS VOID\r\nRETURN\r\nEND CLASS\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            var t1 = Edit(t0, src.IndexOf("END CLASS", StringComparison.Ordinal) + 4, "CLASS".Length, "RECORD");
            AssertEqualsFullParse(t1, Opt);
            Assert.Equal(XsReparseOutcome.IncrementalMember, t1.LastReparseOutcome);
        }

        /// <summary>
        /// Deleting the member behind an attribute line leaves the attribute line as the last thing
        /// of a container that runs to the end of the file. The member loop folds it into the end-of-file token of the slice,
        /// which the reparse discards; the parsed members must still cover the whole range (no text may get lost).
        /// </summary>
        [Theory]
        [InlineData("NAMESPACE N\r\nFUNCTION F() AS INT\r\nRETURN 1\r\n[Serializable]\r\nCLASS C\r\nEXPORT x AS INT\r\nEND CLASS\r\n", "CLASS C\r\nEXPORT x AS INT\r\nEND CLASS\r\n")]
        [InlineData("BEGIN NAMESPACE N\r\nFUNCTION F() AS INT\r\nRETURN 1\r\n[Serializable]\r\nCLASS C\r\nEXPORT x AS INT\r\nEND CLASS\r\n", "CLASS C\r\nEXPORT x AS INT\r\nEND CLASS\r\n")]
        [InlineData("CLASS C\r\nEXPORT x AS INT\r\n[Obsolete]\r\nMETHOD M() AS VOID\r\nRETURN\r\n", "METHOD M() AS VOID\r\nRETURN\r\n")]
        public void Edit_DeleteMemberBehindAttributeAtEndOfFile_KeepsText(string source, string delete)
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(source), Opt);
            var t1 = Edit(t0, source.IndexOf(delete, StringComparison.Ordinal), delete.Length, "");
            Assert.Equal(source.Replace(delete, ""), t1.Root.ToFullString());
            AssertEqualsFullParse(t1, Opt);
        }

        /// <summary>
        /// Attribute lines above a type's END line (the END keeps its type, the attributes are skipped tokens on
        /// it). Member edits next to them stay incremental (the scan events of the old tokens, where the attributes are trivia of
        /// END, equal those of the relexed ones); typing or deleting such a line equals a full parse at every step.
        /// </summary>
        [Fact]
        public void Edit_AttributeLineAboveEndLine_EqualsFullParse()
        {
            const string src = "CLASS A\r\nCLASS N\r\nEXPORT y AS INT\r\n[Attr]\r\nEND CLASS\r\nMETHOD M() AS VOID\r\nRETURN\r\n[Attr]\r\nEND CLASS\r\nFUNCTION F() AS VOID\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            foreach (var (anchor, offset) in new[] { ("y AS INT", 1), ("RETURN\r\n[", 6) })
            {
                var t1 = Edit(t0, src.IndexOf(anchor, StringComparison.Ordinal) + offset, 0, "x");
                AssertEqualsFullParse(t1, Opt);
                Assert.Equal(XsReparseOutcome.IncrementalMember, t1.LastReparseOutcome);
                Assert.Equal(XsReparseOutcome.IncrementalMember, t1.LastMemberOutcome);
            }
            foreach (var at in new[] { "END CLASS\r\nFUNCTION", "RETURN\r\n[", "EXPORT y" })
            {
                var t = t0;
                int pos = src.IndexOf(at, StringComparison.Ordinal);
                foreach (var ch in "[Attr]\r\n")
                {
                    t = Edit(t, pos++, 0, ch.ToString());
                    AssertEqualsFullParse(t, Opt);
                }
            }
            var t2 = Edit(t0, src.IndexOf("[Attr]", StringComparison.Ordinal), "[Attr]\r\n".Length, "");
            AssertEqualsFullParse(t2, Opt);
        }

        /// <summary>An edit in the body of a method with a continued attribute ([Fact];) in a class in a namespace.</summary>
        [Fact]
        public void Edit_InMethodWithContinuedAttribute()
        {
            const string src = "BEGIN NAMESPACE N\r\nCLASS C\r\n[Fact];\r\nMETHOD T() AS VOID\r\nx := 1\r\nRETURN\r\n[Fact];\r\nMETHOD U() AS VOID\r\nRETURN\r\nEND CLASS\r\nEND NAMESPACE\r\n";
            var options = XSharpParseOptions.Default;
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), options);
            var t1 = Edit(t0, src.IndexOf("x := 1", StringComparison.Ordinal) + 5, 1, "42");
            AssertEqualsFullParse(t1, options);
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
        }

        /// <summary>
        /// An edit in a member of a nested type with attribute lists ([Serializable];): PresetTypeEnds must hit the
        /// token behind the lists (the first modifier or keyword), the token the nested-type scan records.
        /// </summary>
        [Fact]
        public void Edit_NestedTypeWithAttributeLists()
        {
            const string src = "CLASS Outer\r\n[Serializable][Description(\"d\")];\r\nPUBLIC CLASS Inner\r\nMETHOD M() AS VOID\r\nx := 1\r\nRETURN\r\nCLASS Deep\r\nEND CLASS\r\nEND CLASS\r\nMETHOD N() AS VOID\r\nRETURN\r\nEND CLASS\r\n";
            var options = XSharpParseOptions.Default;
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), options);
            var t1 = Edit(t0, src.IndexOf("x := 1", StringComparison.Ordinal) + 5, 1, "42");
            AssertEqualsFullParse(t1, options);
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
            var t2 = Edit(t0, src.IndexOf("METHOD N", StringComparison.Ordinal) + 8, 0, "x");
            AssertEqualsFullParse(t2, options);
            Assert.True(t2.LastParseWasIncremental, t2.LastReparseOutcome.ToString());
            // an edit in Inner's attribute argument re-parses Inner as a whole: the range holds a type with attribute lists,
            // whose END-line answer PresetTypeEnds gives at the token behind the lists (PUBLIC)
            var t3 = Edit(t0, src.IndexOf("\"d\"", StringComparison.Ordinal) + 1, 1, "e");
            AssertEqualsFullParse(t3, options);
            Assert.Equal(XsReparseOutcome.IncrementalMember, t3.LastReparseOutcome);
        }

        /// <summary>An edit inside an attribute argument re-parses that member.</summary>
        [Fact]
        public void Edit_AttributeArgument()
        {
            const string src = "CLASS C\r\n[Obsolete(\"x\")];\r\nMETHOD M() AS VOID\r\nRETURN\r\nMETHOD N() AS VOID\r\nRETURN\r\nEND CLASS\r\n";
            var options = XSharpParseOptions.Default;
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), options);
            var t1 = Edit(t0, src.IndexOf("\"x\"", StringComparison.Ordinal) + 1, 1, "yz");
            AssertEqualsFullParse(t1, options);
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
        }

        /// <summary>A class with END CLASS around a multi-line property.</summary>
        private const string PropertyClass =
            "CLASS C\r\n" +
            "    METHOD M() AS VOID\r\n" +
            "        RETURN\r\n" +
            "    PROPERTY P AS INT\r\n" +
            "        GET\r\n" +
            "            RETURN _p\r\n" +
            "        END GET\r\n" +
            "        SET\r\n" +
            "            _p := value\r\n" +
            "        END SET\r\n" +
            "    END PROPERTY\r\n" +
            "    METHOD N() AS VOID\r\n" +
            "        RETURN\r\n" +
            "END CLASS\r\n";

        /// <summary>Typing inside the GET block of a multi-line property re-parses that member only.</summary>
        [Fact]
        public void Edit_InsideGetBody()
        {
            var options = XSharpParseOptions.Default;
            var t0 = XsSyntaxTree.ParseText(SourceText.From(PropertyClass), options);
            var t1 = Edit(t0, PropertyClass.IndexOf("RETURN _p", StringComparison.Ordinal) + 9, 0, "x");
            Assert.Equal(XsReparseOutcome.IncrementalMember, t1.LastReparseOutcome);
            Assert.True(t1.LastParseWasIncremental);
            AssertEqualsFullParse(t1, options);
            var cls = Assert.IsType<TypeDeclarationSyntax>(t1.Root.Members.Single());
            Assert.Same(Green(Assert.IsType<TypeDeclarationSyntax>(t0.Root.Members.Single()).Members[0]), Green(cls.Members[0]));
            Assert.IsType<PropertyDeclarationSyntax>(cls.Members[1]);
        }

        /// <summary>Deleting END GET or END PROPERTY falls back or still equals a full parse.</summary>
        [Theory]
        [InlineData("        END GET\r\n")]
        [InlineData("    END PROPERTY\r\n")]
        [InlineData("        END SET\r\n")]
        public void Edit_DeleteEndGet_EqualsFullParse(string line)
        {
            var options = XSharpParseOptions.Default;
            var t0 = XsSyntaxTree.ParseText(SourceText.From(PropertyClass), options);
            var t1 = Edit(t0, PropertyClass.IndexOf(line, StringComparison.Ordinal), line.Length, "");
            AssertEqualsFullParse(t1, options);
            Assert.Empty(t1.GetParseDiagnostics());
        }

        private const string EventOperatorClass =
            "CLASS C\r\n" +
            "    METHOD M() AS VOID\r\n" +
            "        RETURN\r\n" +
            "    EVENT E AS EventHandler\r\n" +
            "        ADD\r\n" +
            "            _e += value\r\n" +
            "        END ADD\r\n" +
            "        REMOVE\r\n" +
            "            _e -= value\r\n" +
            "        END REMOVE\r\n" +
            "    END EVENT\r\n" +
            "    OPERATOR >>(a AS C, n AS INT) AS C\r\n" +
            "        IF n > 0\r\n" +
            "            RETURN a\r\n" +
            "        ENDIF\r\n" +
            "        RETURN a\r\n" +
            "    END OPERATOR\r\n" +
            "    METHOD N() AS VOID\r\n" +
            "        RETURN\r\n" +
            "END CLASS\r\n";

        /// <summary>Typing inside the ADD block of a multi-line event re-parses that member only.</summary>
        [Fact]
        public void Edit_InsideAddBlock()
        {
            var options = XSharpParseOptions.Default;
            var t0 = XsSyntaxTree.ParseText(SourceText.From(EventOperatorClass), options);
            var t1 = Edit(t0, EventOperatorClass.IndexOf("_e += value", StringComparison.Ordinal) + 2, 0, "x");
            Assert.Equal(XsReparseOutcome.IncrementalMember, t1.LastReparseOutcome);
            Assert.True(t1.LastParseWasIncremental);
            AssertEqualsFullParse(t1, options);
            var cls = Assert.IsType<TypeDeclarationSyntax>(t1.Root.Members.Single());
            var old = Assert.IsType<TypeDeclarationSyntax>(t0.Root.Members.Single());
            Assert.Same(Green(old.Members[0]), Green(cls.Members[0]));
            Assert.Same(Green(old.Members[2]), Green(cls.Members[2]));
            Assert.IsType<EventDeclarationSyntax>(cls.Members[1]);
        }

        /// <summary>Typing inside the body of an OPERATOR &gt;&gt; re-parses that member only (the comparison stays one).</summary>
        [Fact]
        public void Edit_InsideOperatorBody()
        {
            var options = XSharpParseOptions.Default;
            var t0 = XsSyntaxTree.ParseText(SourceText.From(EventOperatorClass), options);
            var t1 = Edit(t0, EventOperatorClass.IndexOf("n > 0", StringComparison.Ordinal) + 4, 1, "10");
            Assert.Equal(XsReparseOutcome.IncrementalMember, t1.LastReparseOutcome);
            Assert.True(t1.LastParseWasIncremental);
            AssertEqualsFullParse(t1, options);
            var cls = Assert.IsType<TypeDeclarationSyntax>(t1.Root.Members.Single());
            var old = Assert.IsType<TypeDeclarationSyntax>(t0.Root.Members.Single());
            Assert.Same(Green(old.Members[1]), Green(cls.Members[1]));
            var op = Assert.IsType<OperatorDeclarationSyntax>(cls.Members[2]);
            Assert.Equal(XsSyntaxKind.GT, op.SecondGreaterThanToken.Kind());
        }

        /// <summary>Deleting END ADD or END EVENT falls back or still equals a full parse.</summary>
        [Theory]
        [InlineData("        END ADD\r\n")]
        [InlineData("    END EVENT\r\n")]
        [InlineData("    END OPERATOR\r\n")]
        public void Edit_DeleteEventOperatorEnd_EqualsFullParse(string line)
        {
            var options = XSharpParseOptions.Default;
            var t0 = XsSyntaxTree.ParseText(SourceText.From(EventOperatorClass), options);
            var t1 = Edit(t0, EventOperatorClass.IndexOf(line, StringComparison.Ordinal), line.Length, "");
            AssertEqualsFullParse(t1, options);
            Assert.Empty(t1.GetParseDiagnostics());
        }

        /// <summary>Typing inside the body of a DESTRUCTOR member re-parses that member only.</summary>
        [Fact]
        public void Edit_InsideDestructorBody()
        {
            const string src =
                "CLASS C\r\n" +
                "    METHOD M() AS VOID\r\n" +
                "        RETURN\r\n" +
                "    DESTRUCTOR()\r\n" +
                "        Close()\r\n" +
                "    END DESTRUCTOR\r\n" +
                "    METHOD N() AS VOID\r\n" +
                "        RETURN\r\n" +
                "END CLASS\r\n";
            var options = XSharpParseOptions.Default;
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), options);
            var t1 = Edit(t0, src.IndexOf("Close()", StringComparison.Ordinal) + 5, 0, "x");
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t1, options);
            var cls = Assert.IsType<TypeDeclarationSyntax>(t1.Root.Members.Single());
            var old = Assert.IsType<TypeDeclarationSyntax>(t0.Root.Members.Single());
            Assert.Same(Green(old.Members[0]), Green(cls.Members[0]));
            Assert.Same(Green(old.Members[2]), Green(cls.Members[2]));
            Assert.IsType<DestructorDeclarationSyntax>(cls.Members[1]);
        }

        /// <summary>The VO form DESTRUCTOR CLASS Foo at file level, edited in its body.</summary>
        [Fact]
        public void Edit_InsideDestructorClassMember()
        {
            const string src =
                "FUNCTION F() AS VOID\r\n" +
                "    RETURN\r\n" +
                "DESTRUCTOR CLASS Foo\r\n" +
                "    Close()\r\n" +
                "END DESTRUCTOR\r\n" +
                "FUNCTION G() AS VOID\r\n" +
                "    RETURN\r\n";
            var options = XSharpParseOptions.Default;
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), options);
            var t1 = Edit(t0, src.IndexOf("Close()", StringComparison.Ordinal) + 5, 0, "x");
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t1, options);
            Assert.Same(Green(t0.Root.Members[0]), Green(t1.Root.Members[0]));
            Assert.IsType<DestructorDeclarationSyntax>(t1.Root.Members[1]);
            Assert.Same(Green(t0.Root.Members[2]), Green(t1.Root.Members[2]));
        }

        /// <summary>An edit in the value of a DEFINE re-parses that DEFINE only.</summary>
        [Fact]
        public void Edit_InDefineValue()
        {
            const string src =
                "FUNCTION F() AS VOID\r\n" +
                "    RETURN\r\n" +
                "DEFINE A := 1 + 2\r\n" +
                "GLOBAL g AS INT\r\n" +
                "FUNCTION G() AS VOID\r\n" +
                "    RETURN\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            var t1 = Edit(t0, src.IndexOf("1 + 2", StringComparison.Ordinal) + 1, 0, "0");
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t1, Opt);
            Assert.Equal("DEFINE A := Binary(+)[Literal, Literal]", TreeDump.Shape(Assert.IsType<DefineDeclarationSyntax>(t1.Root.Members[1])));
            Assert.Same(Green(t0.Root.Members[0]), Green(t1.Root.Members[0]));
            Assert.Same(Green(t0.Root.Members[2]), Green(t1.Root.Members[2]));
            Assert.Same(Green(t0.Root.Members[3]), Green(t1.Root.Members[3]));
        }

        /// <summary>
        /// An edit in the last method of a VO class without END CLASS that a DEFINE and a GLOBAL
        /// follow (they end the class) equals a full parse.
        /// </summary>
        [Fact]
        public void Edit_InLastMethodOfVoClassBeforeDefine()
        {
            const string src =
                "CLASS C\r\n" +
                "EXPORT x AS INT\r\n" +
                "METHOD M() CLASS C\r\n" +
                "    RETURN x\r\n" +
                "DEFINE Z := 1\r\n" +
                "GLOBAL g AS INT\r\n" +
                "FUNCTION F() AS VOID\r\n" +
                "    RETURN\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            var t1 = Edit(t0, src.IndexOf("RETURN x", StringComparison.Ordinal) + 8, 0, "y");
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t1, Opt);
            Assert.Equal(new[] { XsSyntaxKind.ClassDeclaration, XsSyntaxKind.DefineDeclaration, XsSyntaxKind.GlobalDeclaration, XsSyntaxKind.FunctionDeclaration },
                t1.Root.Members.Select(m => m.Kind()));
            Assert.Equal(2, Assert.IsType<TypeDeclarationSyntax>(t1.Root.Members[0]).Members.Count);
            Assert.Same(Green(t0.Root.Members[1]), Green(t1.Root.Members[1]));
        }

        /// <summary>An edit in the target of a _DLL FUNCTION re-parses that declaration only.</summary>
        [Fact]
        public void Edit_InDllTarget()
        {
            const string src =
                "FUNCTION F() AS VOID\r\n" +
                "    RETURN\r\n" +
                "_DLL FUNCTION GetTickCount() AS DWORD PASCAL:KERNEL32.GetTickCount\r\n" +
                "FUNCTION G() AS VOID\r\n" +
                "    RETURN\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            var t1 = Edit(t0, src.IndexOf("GetTickCount\r\n", StringComparison.Ordinal) + 3, 0, "x");
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t1, Opt);
            Assert.Equal("GetxTickCount", Assert.IsType<DllDeclarationSyntax>(t1.Root.Members[1]).Target!.EntryPoint.Text);
            Assert.Same(Green(t0.Root.Members[0]), Green(t1.Root.Members[0]));
            Assert.Same(Green(t0.Root.Members[2]), Green(t1.Root.Members[2]));
            // dropping the ':' turns the target into skipped tokens of that line (a missing ':'), and typing it back restores it
            int colon = src.IndexOf(":KERNEL32", StringComparison.Ordinal);
            var t2 = Edit(t0, colon, 1, " ");
            AssertEqualsFullParse(t2, Opt);
            var t3 = Edit(t2, colon, 1, ":");
            AssertEqualsFullParse(t3, Opt);
            Assert.Equal(XsSyntaxKind.DllDeclaration, t3.Root.Members[1].Kind());
        }

        /// <summary>An edit in the last method of a VO class without END CLASS that a _DLL FUNCTION follows equals a full parse.</summary>
        [Fact]
        public void Edit_InLastMethodOfVoClassBeforeDll()
        {
            const string src =
                "CLASS C\r\n" +
                "EXPORT x AS INT\r\n" +
                "METHOD M() CLASS C\r\n" +
                "    RETURN x\r\n" +
                "_DLL FUNCTION K() AS INT PASCAL:KERNEL32.K\r\n" +
                "FUNCTION F() AS VOID\r\n" +
                "    RETURN\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            var t1 = Edit(t0, src.IndexOf("RETURN x", StringComparison.Ordinal) + 8, 0, "y");
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t1, Opt);
            Assert.Equal(new[] { XsSyntaxKind.ClassDeclaration, XsSyntaxKind.DllDeclaration, XsSyntaxKind.FunctionDeclaration }, t1.Root.Members.Select(m => m.Kind()));
            Assert.Equal(2, Assert.IsType<TypeDeclarationSyntax>(t1.Root.Members[0]).Members.Count);
            Assert.Same(Green(t0.Root.Members[1]), Green(t1.Root.Members[1]));
        }

        /// <summary>
        /// GLOBAL behind a VO class ends the class, STATIC behind it is a field of the class. Editing
        /// one into the other (and back) moves the line into or out of the class; the result equals a full parse.
        /// </summary>
        [Fact]
        public void Edit_GlobalToStaticBehindVoClass()
        {
            const string src =
                "CLASS C\r\n" +
                "EXPORT x AS INT\r\n" +
                "GLOBAL g AS INT\r\n" +
                "FUNCTION F() AS VOID\r\n" +
                "    RETURN\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            int position = src.IndexOf("GLOBAL", StringComparison.Ordinal);
            var t1 = Edit(t0, position, "GLOBAL".Length, "STATIC");
            AssertEqualsFullParse(t1, Opt);
            Assert.Equal(new[] { XsSyntaxKind.ClassDeclaration, XsSyntaxKind.FunctionDeclaration }, t1.Root.Members.Select(m => m.Kind()));
            Assert.Equal(2, Assert.IsType<TypeDeclarationSyntax>(t1.Root.Members[0]).Members.Count);
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
            Assert.Equal(XsReparseOutcome.IncrementalRange, t1.LastReparseOutcome);     // the edited line starts an entity: it and the one before are re-parsed
            var t2 = Edit(t1, position, "STATIC".Length, "GLOBAL");
            AssertEqualsFullParse(t2, Opt);
            Assert.True(t2.LastParseWasIncremental, t2.LastReparseOutcome.ToString());
            Assert.Equal(XsReparseOutcome.Incremental, t2.LastReparseOutcome);
            Assert.Equal(new[] { XsSyntaxKind.ClassDeclaration, XsSyntaxKind.GlobalDeclaration, XsSyntaxKind.FunctionDeclaration },
                t2.Root.Members.Select(m => m.Kind()));
        }

        /// <summary>A VOSTRUCT is one top-level member; an edit in a member line re-parses the struct only.</summary>
        [Fact]
        public void Edit_InVoStructMember()
        {
            const string src =
                "FUNCTION F() AS VOID\r\n" +
                "    RETURN\r\n" +
                "VOSTRUCT S\r\n" +
                "    MEMBER x AS INT\r\n" +
                "    MEMBER DIM a[10] AS BYTE\r\n" +
                "UNION U\r\n" +
                "    MEMBER n AS DWORD\r\n" +
                "END UNION\r\n" +
                "FUNCTION G() AS VOID\r\n" +
                "    RETURN\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            var t1 = Edit(t0, src.IndexOf("a[10]", StringComparison.Ordinal) + 3, 0, "0");
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t1, Opt);
            Assert.Equal("VOSTRUCT S [MEMBER x AS INT; MEMBER DIM a[1] AS BYTE]", TreeDump.Shape(t1.Root.Members[1]));
            Assert.Same(Green(t0.Root.Members[0]), Green(t1.Root.Members[0]));
            Assert.Same(Green(t0.Root.Members[2]), Green(t1.Root.Members[2]));
            Assert.Same(Green(t0.Root.Members[3]), Green(t1.Root.Members[3]));
            // an edit in a member of the UNION with its END line
            var t2 = Edit(t1, t1.Text.ToString().IndexOf("DWORD", StringComparison.Ordinal), "DWORD".Length, "INT");
            Assert.True(t2.LastParseWasIncremental, t2.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t2, Opt);
            Assert.Equal("UNION U [MEMBER n AS INT] END", TreeDump.Shape(t2.Root.Members[2]));
            // a member line turned into a statement ends the struct there (a skipped entity follows), and back
            int position = src.IndexOf("MEMBER x", StringComparison.Ordinal);
            var t3 = Edit(t0, position, "MEMBER".Length, "x :=");
            AssertEqualsFullParse(t3, Opt);
            var t4 = Edit(t3, position, "x :=".Length, "MEMBER");
            AssertEqualsFullParse(t4, Opt);
            Assert.Equal(XsSyntaxKind.VoStructDeclaration, t4.Root.Members[1].Kind());
        }

        /// <summary>Typing a new MEMBER line behind the last member of a VOSTRUCT without END line; the result equals a full parse.</summary>
        [Fact]
        public void Edit_AddMemberLine()
        {
            const string src =
                "VOSTRUCT S\r\n" +
                "    MEMBER x AS INT\r\n" +
                "    MEMBER y AS INT\r\n" +
                "FUNCTION G() AS VOID\r\n" +
                "    RETURN\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            int position = src.IndexOf("FUNCTION", StringComparison.Ordinal);
            var t1 = t0;
            var typed = "    MEMBER z AS INT\r\n";
            for (int i = 0; i < typed.Length; i++)
            {
                t1 = Edit(t1, position + i, 0, typed.Substring(i, 1));
                AssertEqualsFullParse(t1, Opt);
            }
            Assert.Equal("VOSTRUCT S [MEMBER x AS INT; MEMBER y AS INT; MEMBER z AS INT]", TreeDump.Shape(t1.Root.Members[0]));
            Assert.IsType<FunctionDeclarationSyntax>(t1.Root.Members[1]);
            // the same at the end of the file
            const string atEnd = "VOSTRUCT S\r\n    MEMBER x AS INT\r\n";
            var e0 = XsSyntaxTree.ParseText(SourceText.From(atEnd), Opt);
            var e1 = Edit(e0, atEnd.Length, 0, "    MEMBER z AS INT\r\n");
            AssertEqualsFullParse(e1, Opt);
            Assert.Equal("VOSTRUCT S [MEMBER x AS INT; MEMBER z AS INT]", TreeDump.Shape(e1.Root.Members.Single()));
        }

        /// <summary>
        /// Typing the INIT clause behind a procedure header, and the XPP style INIT prefix in front of PROCEDURE (also in
        /// front of a function body that follows), each character at a time; every state equals a full parse.
        /// </summary>
        [Fact]
        public void Edit_TypeInitClauseAndPrefix()
        {
            const string src =
                "PROCEDURE A()\r\n" +
                "    RETURN\r\n" +
                "PROCEDURE B()\r\n" +
                "    RETURN\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            var t1 = t0;
            const string clause = " _INIT3";
            int position = src.IndexOf("A()", StringComparison.Ordinal) + 3;
            for (int i = 0; i < clause.Length; i++)
            {
                t1 = Edit(t1, position + i, 0, clause.Substring(i, 1));
                AssertEqualsFullParse(t1, Opt);
            }
            Assert.Equal(XsSyntaxKind.INIT3, Assert.IsType<FunctionDeclarationSyntax>(t1.Root.Members[0]).InitExitClause.Kind());
            Assert.Same(Green(t0.Root.Members[1]), Green(t1.Root.Members[1]));
            // the prefix in front of B: "init " typed in front of PROCEDURE ends A's body at the same place as before
            var t2 = t1;
            int bPosition = t2.Text.ToString().IndexOf("PROCEDURE B", StringComparison.Ordinal);
            const string prefix = "init ";
            for (int i = 0; i < prefix.Length; i++)
            {
                t2 = Edit(t2, bPosition + i, 0, prefix.Substring(i, 1));
                AssertEqualsFullParse(t2, Opt);
            }
            Assert.Equal(XsSyntaxKind.INIT, Assert.IsType<FunctionDeclarationSyntax>(t2.Root.Members[1]).InitExitPrefix.Kind());
            // and removed again
            var t3 = Edit(t2, bPosition, prefix.Length, "");
            AssertEqualsFullParse(t3, Opt);
            Assert.Equal(XsSyntaxKind.None, Assert.IsType<FunctionDeclarationSyntax>(t3.Root.Members[1]).InitExitPrefix.Kind());
        }

        /// <summary>
        /// A file-wide MEMVAR, FIELD or PUBLIC line between two entities; edits inside it, turning its keyword into a
        /// function keyword (it then belongs to nothing / starts a procedure) and back equal a full parse.
        /// </summary>
        [Fact]
        public void Edit_InFileWideVariableLine()
        {
            const string src =
                "DEFINE D := 1\r\n" +
                "MEMVAR a, b\r\n" +
                "FIELD f IN Customer\r\n" +
                "PUBLIC g := 1\r\n" +
                "FUNCTION F() AS VOID\r\n" +
                "    RETURN\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            Assert.Equal(new[] { "DEFINE D := Literal", "MEMVAR a, b", "FIELD f IN Customer", "PUBLIC g := Literal", "FunctionDeclaration" }, t0.Root.Members.Select(m => TreeDump.Shape(m)));
            var t1 = Edit(t0, src.IndexOf("b\r\n", StringComparison.Ordinal) + 1, 0, ", c");
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t1, Opt);
            Assert.Equal("MEMVAR a, b, c", TreeDump.Shape(t1.Root.Members[1]));
            Assert.Same(Green(t0.Root.Members[4]), Green(t1.Root.Members[4]));       // (the previous member is re-parsed with an edited first line)
            var t2 = Edit(t1, t1.Text.ToString().IndexOf("PUBLIC g", StringComparison.Ordinal) + 7, 1, "arr[2]");
            AssertEqualsFullParse(t2, Opt);
            Assert.Equal("PUBLIC arr[1] := Literal", TreeDump.Shape(t2.Root.Members[3]));
            // MEMVAR turned into a statement keyword and back: the line leaves and re-enters the member list
            int position = t2.Text.ToString().IndexOf("MEMVAR", StringComparison.Ordinal);
            var t3 = Edit(t2, position, "MEMVAR".Length, "x :=");
            AssertEqualsFullParse(t3, Opt);
            var t4 = Edit(t3, position, "x :=".Length, "MEMVAR");
            AssertEqualsFullParse(t4, Opt);
            Assert.Equal(XsSyntaxKind.FileWideVariableDeclaration, t4.Root.Members[1].Kind());
            // a FUNCTION line above the MEMVAR line takes it into its body, as a statement
            var t5 = Edit(t4, 0, "DEFINE D := 1".Length, "FUNCTION G()");
            AssertEqualsFullParse(t5, Opt);
            Assert.Equal(XsSyntaxKind.FunctionDeclaration, t5.Root.Members[0].Kind());
            Assert.Empty(t5.Root.DescendantNodes().OfType<FileWideVariableDeclarationSyntax>().Where(n => n.SpanStart < t5.Text.ToString().IndexOf("FUNCTION F", StringComparison.Ordinal)));
        }

        /// <summary>
        /// Edits that add, change and remove memvar and FIELD lines in a function and in a type method, with
        /// and without the memvar option and in both modes, equal a full parse, including the Compiler mode diagnostic on the memvar
        /// keyword (without memvars a PRIVATE line in the type method becomes a field and the method ends there).
        /// </summary>
        [Fact]
        public void Edit_MemvarAndFieldLines()
        {
            const string src =
                "CLASS C\r\n" +
                "METHOD M() AS VOID\r\n" +
                "    FIELD f IN Customer\r\n" +
                "    RETURN\r\n" +
                "METHOD N() AS VOID\r\n" +
                "    RETURN\r\n" +
                "END CLASS\r\n" +
                "FUNCTION F() AS VOID\r\n" +
                "    PRIVATE p := 1\r\n" +
                "    RETURN\r\n";
            foreach (var options in new[] { Opt, TestParser.VOMemvars })
            {
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    var t0 = XsSyntaxTree.ParseText(SourceText.From(src), options, mode);
                    var t1 = Edit(t0, src.IndexOf("p := 1", StringComparison.Ordinal), 1, "pp");
                    Assert.True(t1.LastParseWasIncremental, options.SupportsMemvars + " " + mode + ": " + t1.LastReparseOutcome);
                    AssertEqualsFullParse(t1, options);
                    var t2 = Edit(t1, t1.Text.ToString().IndexOf("    RETURN", StringComparison.Ordinal), 0, "    PRIVATE x\r\n");
                    Assert.True(t2.LastParseWasIncremental, options.SupportsMemvars + " " + mode + ": " + t2.LastReparseOutcome);
                    AssertEqualsFullParse(t2, options);
                    var cls = Assert.IsType<TypeDeclarationSyntax>(t2.Root.Members[0]);
                    Assert.Equal(!options.SupportsMemvars, cls.Members.OfType<FieldDeclarationSyntax>().Any());
                    var t3 = Edit(t2, t2.Text.ToString().IndexOf("PRIVATE x", StringComparison.Ordinal), "PRIVATE".Length, "MEMVAR");
                    AssertEqualsFullParse(t3, options);
                    Assert.Equal(2, Assert.IsType<TypeDeclarationSyntax>(t3.Root.Members[0]).Members.Count);     // MEMVAR x: a statement of M
                    var t4 = Edit(t3, t3.Text.ToString().IndexOf("FIELD f", StringComparison.Ordinal), "FIELD".Length, "field:");
                    AssertEqualsFullParse(t4, options);
                }
            }
        }

        /// <summary>
        /// A Compiler mode tree of a file with <c>#pragma options("memvar", ...)</c> does not
        /// reparse incrementally (the slice parser cannot see the pragma), the fallback equals a full parse; an Ide mode tree
        /// (no pragma evaluation) still reparses incrementally.
        /// </summary>
        [Fact]
        public void Edit_WithMemvarPragma()
        {
            const string src =
                "#pragma options(\"memvar\", on)\r\n" +
                "FUNCTION F() AS VOID\r\n" +
                "    PRIVATE p := 1\r\n" +
                "    RETURN\r\n" +
                "FUNCTION G() AS VOID\r\n" +
                "    RETURN\r\n";
            var compiler = XsSyntaxTree.ParseText(SourceText.From(src), Opt, XsParseMode.Compiler);
            Assert.Empty(compiler.GetParseDiagnostics());
            var c1 = Edit(compiler, src.IndexOf("p := 1", StringComparison.Ordinal), 1, "pp");
            Assert.Equal(XsReparseOutcome.MemvarPragmas, c1.LastReparseOutcome);
            AssertEqualsFullParse(c1, Opt);
            Assert.Empty(c1.GetParseDiagnostics());
            var c2 = Edit(c1, c1.Text.ToString().IndexOf("    RETURN\r\nFUNCTION G", StringComparison.Ordinal), 0, "    PRIVATE q\r\n");
            AssertEqualsFullParse(c2, Opt);
            Assert.Empty(c2.GetParseDiagnostics());

            var ide = XsSyntaxTree.ParseText(SourceText.From(src), Opt, XsParseMode.Ide);
            var i1 = Edit(ide, src.IndexOf("p := 1", StringComparison.Ordinal), 1, "pp");
            Assert.True(i1.LastParseWasIncremental, i1.LastReparseOutcome.ToString());
            AssertEqualsFullParse(i1, Opt);
        }

        /// <summary>
        /// PUBLIC behind a VO class is a field of it, behind its END CLASS a file-wide declaration; an edit that adds or
        /// removes the END CLASS line moves the PUBLIC line between the two, equal to a full parse.
        /// </summary>
        [Fact]
        public void Edit_PublicBehindVoClassAndEndClass()
        {
            const string src =
                "CLASS C\r\n" +
                "EXPORT x AS INT\r\n" +
                "END CLASS\r\n" +
                "PUBLIC g\r\n" +
                "FUNCTION F() AS VOID\r\n" +
                "    RETURN\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            Assert.Equal(XsSyntaxKind.FileWideVariableDeclaration, t0.Root.Members[1].Kind());
            var t1 = Edit(t0, 0, "CLASS C\r\nEXPORT x AS INT\r\nEND CLASS\r\n".Length, "CLASS C\r\nEXPORT x AS INT\r\n");
            AssertEqualsFullParse(t1, Opt);
            Assert.Equal(new[] { XsSyntaxKind.ClassDeclaration, XsSyntaxKind.FunctionDeclaration }, t1.Root.Members.Select(m => m.Kind()));
            Assert.Equal(2, Assert.IsType<TypeDeclarationSyntax>(t1.Root.Members[0]).Members.Count);
            var t2 = Edit(t1, "CLASS C\r\nEXPORT x AS INT\r\n".Length, 0, "END CLASS\r\n");
            AssertEqualsFullParse(t2, Opt);
            Assert.Equal(XsSyntaxKind.FileWideVariableDeclaration, t2.Root.Members[1].Kind());
        }

        /// <summary>
        /// An edit in the last method of a VO class without END CLASS that an INIT PROCEDURE follows (it ends
        /// the class like PROCEDURE) equals a full parse.
        /// </summary>
        [Fact]
        public void Edit_InLastMethodOfVoClassBeforeInitProcedure()
        {
            const string src =
                "CLASS C\r\n" +
                "EXPORT x AS INT\r\n" +
                "METHOD M() CLASS C\r\n" +
                "    RETURN x\r\n" +
                "init procedure P()\r\n" +
                "    RETURN\r\n" +
                "MEMVAR m\r\n" +
                "FUNCTION F() AS VOID\r\n" +
                "    RETURN\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            var t1 = Edit(t0, src.IndexOf("RETURN x", StringComparison.Ordinal) + 8, 0, "y");
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t1, Opt);
            Assert.Equal(new[] { XsSyntaxKind.ClassDeclaration, XsSyntaxKind.ProcedureDeclaration, XsSyntaxKind.FunctionDeclaration }, t1.Root.Members.Select(m => m.Kind()));
            Assert.Equal(2, Assert.IsType<TypeDeclarationSyntax>(t1.Root.Members[0]).Members.Count);
            Assert.Same(Green(t0.Root.Members[1]), Green(t1.Root.Members[1]));
            // the prefix removed: the line is a plain procedure, which ends the class just the same
            var t2 = Edit(t1, t1.Text.ToString().IndexOf("init ", StringComparison.Ordinal), 5, "");
            AssertEqualsFullParse(t2, Opt);
        }

        /// <summary>An edit in the last method of a VO class without END CLASS that a VOSTRUCT follows equals a full parse.</summary>
        [Fact]
        public void Edit_InLastMethodOfVoClassBeforeVoStruct()
        {
            const string src =
                "CLASS C\r\n" +
                "EXPORT x AS INT\r\n" +
                "METHOD M() CLASS C\r\n" +
                "    RETURN x\r\n" +
                "VOSTRUCT S\r\n" +
                "MEMBER m AS INT\r\n" +
                "FUNCTION F() AS VOID\r\n" +
                "    RETURN\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            var t1 = Edit(t0, src.IndexOf("RETURN x", StringComparison.Ordinal) + 8, 0, "y");
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t1, Opt);
            Assert.Equal(new[] { XsSyntaxKind.ClassDeclaration, XsSyntaxKind.VoStructDeclaration, XsSyntaxKind.FunctionDeclaration }, t1.Root.Members.Select(m => m.Kind()));
            Assert.Equal(2, Assert.IsType<TypeDeclarationSyntax>(t1.Root.Members[0]).Members.Count);
            Assert.Same(Green(t0.Root.Members[1]), Green(t1.Root.Members[1]));
        }

        /// <summary>
        /// Stress case (ArrayBase.prg:190): "GET ;" continued onto the next line is no accessor line, so the
        /// property is header-only and the GET line a skipped member. Typing behind the ';' makes it an EOS and GET an accessor
        /// line, which changes where the property ends: the first line of the edited member changed although the edit is
        /// behind its new EOS, so the previous member must be re-parsed too (or a full parse done). Also the reverse edit, and
        /// the same for EVENT / ADD.
        /// </summary>
        [Theory]
        [InlineData("CLASS C\r\n    PROPERTY P AS INT\r\n        GET ;\r\n            RETURN 1\r\n        END GET\r\n    END PROPERTY\r\n    METHOD M() AS VOID\r\n        RETURN\r\nEND CLASS\r\n", "GET ;", "x", 0)]
        [InlineData("CLASS C\r\n    PROPERTY P AS INT\r\n        GET ;x\r\n            RETURN 1\r\n        END GET\r\n    END PROPERTY\r\n    METHOD M() AS VOID\r\n        RETURN\r\nEND CLASS\r\n", "GET ;", "", 1)]
        [InlineData("CLASS C\r\n    EVENT E AS EventHandler\r\n        ADD ;\r\n            _e += value\r\n        END ADD\r\n    END EVENT\r\n    METHOD M() AS VOID\r\n        RETURN\r\nEND CLASS\r\n", "ADD ;", "x", 0)]
        [InlineData("CLASS C\r\n    EVENT E AS EventHandler\r\n        ADD ;x\r\n            _e += value\r\n        END ADD\r\n    END EVENT\r\n    METHOD M() AS VOID\r\n        RETURN\r\nEND CLASS\r\n", "ADD ;", "", 1)]
        [InlineData("PROPERTY P AS INT\r\nGET ;\r\nRETURN 1\r\nEND GET\r\nEND PROPERTY\r\nFUNCTION F() AS VOID\r\nRETURN\r\n", "GET ;", "x", 0)]
        public void Edit_BehindContinuationFlipsAccessorLine_EqualsFullParse(string src, string anchor, string insert, int delete)
        {
            var options = XSharpParseOptions.Default;
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), options);
            var t1 = Edit(t0, src.IndexOf(anchor, StringComparison.Ordinal) + anchor.Length, delete, insert);
            AssertEqualsFullParse(t1, options);
        }

        /// <summary>
        /// A method of a class re-parsed on its own (ParseTypeMemberInLoop over the slice) still ends at
        /// the class-variable line behind it; an edit that removes the AS clause of a PRIVATE field line turns it into a memvar
        /// statement of the method, an edit that adds one to a memvar statement splits the method; inside a function the same
        /// line stays a statement. Each equals a full parse. A PRIVATE line without a type clause is a memvar
        /// statement of the method only with the memvar option (the first part runs with it); without it the line ends the method.
        /// </summary>
        [Fact]
        public void Edit_InMethodBeforeFieldLine()
        {
            var opt = TestParser.VOMemvars;
            const string src =
                "CLASS C\r\n" +
                "METHOD M() AS VOID\r\n" +
                "    PRIVATE p := 1\r\n" +
                "    RETURN\r\n" +
                "PRIVATE f := 1 AS INT\r\n" +
                "PRIVATE STATIC s AS INT\r\n" +
                "METHOD N() AS VOID\r\n" +
                "    RETURN\r\n" +
                "END CLASS\r\n" +
                "FUNCTION F() AS VOID\r\n" +
                "    private o as Object\r\n" +
                "    RETURN\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), opt);
            var kinds0 = new[] { XsSyntaxKind.MethodDeclaration, XsSyntaxKind.FieldDeclaration, XsSyntaxKind.FieldDeclaration, XsSyntaxKind.MethodDeclaration };
            Assert.Equal(kinds0, Assert.IsType<TypeDeclarationSyntax>(t0.Root.Members[0]).Members.Select(m => m.Kind()));

            // typing in the method body: the method alone is re-parsed and ends at the PRIVATE ... AS line
            var t1 = Edit(t0, src.IndexOf("RETURN\r\nPRIVATE f", StringComparison.Ordinal) + 6, 0, " x");
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t1, opt);
            var cls1 = Assert.IsType<TypeDeclarationSyntax>(t1.Root.Members[0]);
            Assert.Equal(kinds0, cls1.Members.Select(m => m.Kind()));
            Assert.Same(Green(Assert.IsType<TypeDeclarationSyntax>(t0.Root.Members[0]).Members[1]), Green(cls1.Members[1]));

            // the AS clause of the first field removed: a memvar statement, which the method body before it takes
            var t2 = Edit(t1, t1.Text.ToString().IndexOf(" AS INT\r\nPRIVATE STATIC", StringComparison.Ordinal), 7, "");
            AssertEqualsFullParse(t2, opt);
            var cls2 = Assert.IsType<TypeDeclarationSyntax>(t2.Root.Members[0]);
            Assert.Equal(new[] { XsSyntaxKind.MethodDeclaration, XsSyntaxKind.FieldDeclaration, XsSyntaxKind.MethodDeclaration }, cls2.Members.Select(m => m.Kind()));
            Assert.Equal(3, Assert.IsType<MethodDeclarationSyntax>(cls2.Members[0]).Body.Statements.Count);

            // an AS clause added to the memvar statement at the top of the method: the method ends in front of it
            var t3 = Edit(t2, t2.Text.ToString().IndexOf("PRIVATE p := 1", StringComparison.Ordinal) + 14, 0, " AS INT");
            AssertEqualsFullParse(t3, opt);
            var cls3 = Assert.IsType<TypeDeclarationSyntax>(t3.Root.Members[0]);
            Assert.Equal(new[] { XsSyntaxKind.MethodDeclaration, XsSyntaxKind.FieldDeclaration }, cls3.Members.Take(2).Select(m => m.Kind()));
            Assert.Empty(Assert.IsType<MethodDeclarationSyntax>(cls3.Members[0]).Body.Statements);

            // typing in the function: PRIVATE name AS type stays its statement
            var t4 = Edit(t3, t3.Text.ToString().IndexOf("as Object", StringComparison.Ordinal) + 9, 0, "x");
            Assert.True(t4.LastParseWasIncremental, t4.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t4, opt);
            Assert.Equal(2, Assert.IsType<FunctionDeclarationSyntax>(t4.Root.Members[1]).Body.Statements.Count);

            // without the memvar option PRIVATE p := 1 is a class variable: the method ends in front of it; edits equal a full parse
            var n0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt);
            var clsN = Assert.IsType<TypeDeclarationSyntax>(n0.Root.Members[0]);
            Assert.Equal(new[] { XsSyntaxKind.MethodDeclaration, XsSyntaxKind.FieldDeclaration }, clsN.Members.Take(2).Select(m => m.Kind()));
            Assert.Empty(Assert.IsType<MethodDeclarationSyntax>(clsN.Members[0]).Body.Statements);
            var n1 = Edit(n0, src.IndexOf("p := 1", StringComparison.Ordinal), 1, "pp");
            AssertEqualsFullParse(n1, Opt);
            var n2 = Edit(n1, n1.Text.ToString().IndexOf("as Object", StringComparison.Ordinal) + 9, 0, "x");
            Assert.True(n2.LastParseWasIncremental, n2.LastReparseOutcome.ToString());      // typing in the function body
            AssertEqualsFullParse(n2, Opt);
            Assert.Equal(2, Assert.IsType<FunctionDeclarationSyntax>(n2.Root.Members[1]).Body.Statements.Count);
        }

        /// <summary>
        /// MEMVAR and FIELD lines among the members of an END-less VO class (they are file-wide
        /// declarations there). Typing into a method body behind them reparses incrementally and equals a full parse
        /// and leaves the other members' green nodes in place; edits of the MEMVAR / FIELD lines themselves equal a full parse, in both modes.
        /// </summary>
        [Fact]
        public void Edit_MemvarAndFieldAmongVoClassMembers()
        {
            const string src =
                "CLASS C\r\n" +
                "EXPORT x AS INT\r\n" +
                "MEMVAR m\r\n" +
                "FIELD f IN Customer\r\n" +
                "EXPORT z AS INT\r\n" +
                "\r\n" +
                "METHOD M() CLASS C\r\n" +
                "    RETURN 1\r\n" +
                "\r\n" +
                "METHOD N() CLASS C\r\n" +
                "    RETURN 2\r\n" +
                "\r\n" +
                "FUNCTION F() AS VOID\r\n" +
                "    RETURN\r\n";
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt, mode);
                var kinds0 = Assert.IsType<TypeDeclarationSyntax>(t0.Root.Members[0]).Members.Select(m => m.Kind()).ToList();
                Assert.Equal(new[] { XsSyntaxKind.FieldDeclaration, XsSyntaxKind.FileWideVariableDeclaration, XsSyntaxKind.FileWideVariableDeclaration, XsSyntaxKind.FieldDeclaration,
                    XsSyntaxKind.MethodDeclaration, XsSyntaxKind.MethodDeclaration }, kinds0);

                // typing in the body of METHOD N: incremental, the declarations in front of it are the same green nodes
                var t1 = Edit(t0, src.IndexOf("RETURN 2", StringComparison.Ordinal) + 8, 0, "3");
                Assert.True(t1.LastParseWasIncremental, mode + ": " + t1.LastReparseOutcome);
                AssertEqualsFullParse(t1, Opt);
                var cls0 = Assert.IsType<TypeDeclarationSyntax>(t0.Root.Members[0]);
                var cls1 = Assert.IsType<TypeDeclarationSyntax>(t1.Root.Members[0]);
                Assert.Equal(kinds0, cls1.Members.Select(m => m.Kind()));
                Assert.Same(Green(cls0.Members[1]), Green(cls1.Members[1]));
                Assert.Same(Green(cls0.Members[2]), Green(cls1.Members[2]));

                // the MEMVAR and FIELD lines edited: whatever path is taken, the tree equals a full parse
                var t2 = Edit(t1, t1.Text.ToString().IndexOf("MEMVAR m", StringComparison.Ordinal) + 8, 0, "m, n");
                AssertEqualsFullParse(t2, Opt);
                var t3 = Edit(t2, t2.Text.ToString().IndexOf("FIELD f", StringComparison.Ordinal), "FIELD".Length, "field:");
                AssertEqualsFullParse(t3, Opt);
                var t4 = Edit(t3, t3.Text.ToString().IndexOf("field:", StringComparison.Ordinal), "field:".Length, "FIELD");
                AssertEqualsFullParse(t4, Opt);
                Assert.Equal(XsSyntaxKind.FileWideVariableDeclaration, Assert.IsType<TypeDeclarationSyntax>(t4.Root.Members[0]).Members[2].Kind());
            }
        }

        /// <summary>
        /// A method with a hard keyword used as a name (<c>exit := 1</c>, <c>loop:Foo()</c>: an
        /// expression statement in Ide mode, a diagnostic in Compiler mode) and an output statement (<c>? x</c>). Typing into the method
        /// reparses it incrementally and equals a full parse, the neighbour method keeps its green node, and turning a name line into
        /// the keyword statement and back changes the statement kind both ways.
        /// </summary>
        [Fact]
        public void Edit_InMethodWithHardKeywordNamesAndQout_IsIncremental()
        {
            const string src =
                "CLASS C\r\n" +
                "METHOD M() AS VOID\r\n" +
                "    exit := 1\r\n" +
                "    loop:Foo()\r\n" +
                "    ? x\r\n" +
                "    RETURN\r\n" +
                "METHOD N() AS VOID\r\n" +
                "    RETURN\r\n" +
                "END CLASS\r\n";
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Opt, mode);
                IEnumerable<XsSyntaxKind> KindsOfM(XsSyntaxTree tree) => Assert.IsType<MethodDeclarationSyntax>(Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]).Members[0]).Body!.Statements.Select(s => s.Kind());
                Assert.Equal(new[] { XsSyntaxKind.ExpressionStatement, XsSyntaxKind.ExpressionStatement, XsSyntaxKind.QoutStatement, XsSyntaxKind.ReturnStatement }, KindsOfM(t0));
                Assert.Equal(mode == XsParseMode.Compiler ? 4 : 0, t0.GetParseDiagnostics().Length);   // two diagnostics per hard keyword line in Compiler mode

                // typing behind the output statement's expression
                var t1 = Edit(t0, src.IndexOf("? x", StringComparison.Ordinal) + 3, 0, "y");
                Assert.True(t1.LastParseWasIncremental, mode + ": " + t1.LastReparseOutcome);
                AssertEqualsFullParse(t1, Opt);
                var cls0 = Assert.IsType<TypeDeclarationSyntax>(t0.Root.Members[0]);
                var cls1 = Assert.IsType<TypeDeclarationSyntax>(t1.Root.Members[0]);
                Assert.Same(Green(cls0.Members[1]), Green(cls1.Members[1]));

                // typing in the value of the hard keyword line
                var t2 = Edit(t1, t1.Text.ToString().IndexOf("exit := 1", StringComparison.Ordinal) + 9, 0, "2");
                Assert.True(t2.LastParseWasIncremental, mode + ": " + t2.LastReparseOutcome);
                AssertEqualsFullParse(t2, Opt);

                // the name line becomes the EXIT statement and back
                var t3 = Edit(t2, t2.Text.ToString().IndexOf("exit := 12", StringComparison.Ordinal), "exit := 12".Length, "EXIT");
                AssertEqualsFullParse(t3, Opt);
                Assert.Equal(new[] { XsSyntaxKind.ExitStatement, XsSyntaxKind.ExpressionStatement, XsSyntaxKind.QoutStatement, XsSyntaxKind.ReturnStatement }, KindsOfM(t3));
                var t4 = Edit(t3, t3.Text.ToString().IndexOf("EXIT", StringComparison.Ordinal), "EXIT".Length, "exit := 12");
                AssertEqualsFullParse(t4, Opt);
                Assert.Equal(KindsOfM(t2), KindsOfM(t4));
            }
        }

        private const string TryClass =
            "CLASS C\r\n" +
            "    METHOD M() AS VOID\r\n" +
            "        TRY\r\n" +
            "            Work()\r\n" +
            "        CATCH e AS Exception\r\n" +
            "            Log(e)\r\n" +
            "        FINALLY\r\n" +
            "            Done()\r\n" +
            "        END TRY\r\n" +
            "        RETURN\r\n" +
            "    METHOD N() AS VOID\r\n" +
            "        BEGIN SEQUENCE\r\n" +
            "            REPEAT\r\n" +
            "                Step()\r\n" +
            "            UNTIL Ready()\r\n" +
            "        RECOVER USING oErr\r\n" +
            "        END SEQUENCE\r\n" +
            "END CLASS\r\n";

        /// <summary>Typing inside a CATCH block re-parses that method only; removing END TRY still equals a full parse.</summary>
        [Fact]
        public void Edit_InsideCatchBlock()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(TryClass), Opt);
            Assert.Empty(t0.GetParseDiagnostics());
            var t1 = Edit(t0, TryClass.IndexOf("Log(e)", StringComparison.Ordinal) + 5, 0, ", 1");
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t1, Opt);
            var cls = Assert.IsType<TypeDeclarationSyntax>(t1.Root.Members.Single());
            Assert.Same(Green(Assert.IsType<TypeDeclarationSyntax>(t0.Root.Members.Single()).Members[1]), Green(cls.Members[1]));
            var guarded = Assert.IsType<TryStatementSyntax>(Assert.IsType<MethodDeclarationSyntax>(cls.Members[0]).Body.Statements[0]);
            Assert.Equal("Log(e, 1)\r\n", guarded.Catches.Single().Block.Statements.Single().ToString());       // the EOS is the line break

            // typing inside the REPEAT of the second method, and removing END TRY of the first
            var t2 = Edit(t0, TryClass.IndexOf("Step()", StringComparison.Ordinal) + 5, 0, "x");
            Assert.True(t2.LastParseWasIncremental, t2.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t2, Opt);
            var line = "        END TRY\r\n";
            var t3 = Edit(t0, TryClass.IndexOf(line, StringComparison.Ordinal), line.Length, "");
            AssertEqualsFullParse(t3, Opt);
            Assert.Equal(2, Assert.IsType<TypeDeclarationSyntax>(t3.Root.Members.Single()).Members.Count);
        }

        private const string SwitchClass =
            "CLASS C\r\n" +
            "    METHOD M(n AS INT) AS VOID\r\n" +
            "        SWITCH n\r\n" +
            "        CASE 1\r\n" +
            "            One()\r\n" +
            "        CASE s AS STRING WHEN s:Length > 0\r\n" +
            "            BEGIN LOCK SELF\r\n" +
            "                Two()\r\n" +
            "            END LOCK\r\n" +
            "        OTHERWISE\r\n" +
            "            NOP\r\n" +
            "        END SWITCH\r\n" +
            "        RETURN\r\n" +
            "    METHOD N(o AS OBJECT) AS VOID\r\n" +
            "        WITH o\r\n" +
            "            :Name := 1\r\n" +
            "        END WITH\r\n" +
            "END CLASS\r\n";

        /// <summary>Typing inside a SWITCH section re-parses that method only; removing END SWITCH still equals a full parse.</summary>
        [Fact]
        public void Edit_InsideSwitchSection()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(SwitchClass), Opt);
            Assert.Empty(t0.GetParseDiagnostics());
            var t1 = Edit(t0, SwitchClass.IndexOf("One()", StringComparison.Ordinal) + 4, 0, "1");
            Assert.True(t1.LastParseWasIncremental, t1.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t1, Opt);
            var cls = Assert.IsType<TypeDeclarationSyntax>(t1.Root.Members.Single());
            Assert.Same(Green(Assert.IsType<TypeDeclarationSyntax>(t0.Root.Members.Single()).Members[1]), Green(cls.Members[1]));
            var statement = Assert.IsType<SwitchStatementSyntax>(Assert.IsType<MethodDeclarationSyntax>(cls.Members[0]).Body.Statements[0]);
            Assert.Equal("One(1)\r\n", statement.Sections[0].Block.Statements.Single().ToString());       // the EOS is the line break

            // typing inside the BEGIN LOCK of the second section and inside the WITH, and removing END SWITCH
            var t2 = Edit(t0, SwitchClass.IndexOf("Two()", StringComparison.Ordinal) + 4, 0, "x");
            Assert.True(t2.LastParseWasIncremental, t2.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t2, Opt);
            var t3 = Edit(t0, SwitchClass.IndexOf(":Name", StringComparison.Ordinal) + 5, 0, "2");
            Assert.True(t3.LastParseWasIncremental, t3.LastReparseOutcome.ToString());
            AssertEqualsFullParse(t3, Opt);
            var line = "        END SWITCH\r\n";
            var t4 = Edit(t0, SwitchClass.IndexOf(line, StringComparison.Ordinal), line.Length, "");
            AssertEqualsFullParse(t4, Opt);
            Assert.Equal(2, Assert.IsType<TypeDeclarationSyntax>(t4.Root.Members.Single()).Members.Count);
        }

        private const string LocalFunctionClass =
            "CLASS C\r\n" +
            "    METHOD M() AS VOID\r\n" +
            "        LOCAL FUNCTION Twice(n AS INT) AS INT\r\n" +
            "            IF n > 10\r\n" +
            "                RETURN n\r\n" +
            "            ENDIF\r\n" +
            "            RETURN n * 2\r\n" +
            "        END FUNCTION\r\n" +
            "        ? Twice(2)\r\n" +
            "    METHOD N() AS VOID\r\n" +
            "        RETURN\r\n" +
            "END CLASS\r\n" +
            "FUNCTION F() AS INT\r\n" +
            "    LOCAL PROCEDURE P()\r\n" +
            "        ? 1\r\n" +
            "    END PROCEDURE\r\n" +
            "    P()\r\n" +
            "    RETURN 1\r\n" +
            "END FUNCTION\r\n";

        /// <summary>
        /// Typing inside a local function's body re-parses the enclosing method only (the enclosing
        /// FUNCTION, a top-level entity, for the local procedure of F).
        /// </summary>
        [Fact]
        public void Edit_InsideLocalFunctionBody()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(LocalFunctionClass), Opt);
            Assert.Empty(t0.GetParseDiagnostics());
            var t1 = Edit(t0, LocalFunctionClass.IndexOf("n * 2", StringComparison.Ordinal) + 5, 0, " + 1");
            Assert.Equal(XsReparseOutcome.IncrementalMember, t1.LastReparseOutcome);
            Assert.True(t1.LastParseWasIncremental);
            AssertEqualsFullParse(t1, Opt);
            var cls = Assert.IsType<TypeDeclarationSyntax>(t1.Root.Members[0]);
            Assert.Same(Green(Assert.IsType<TypeDeclarationSyntax>(t0.Root.Members[0]).Members[1]), Green(cls.Members[1]));
            Assert.Same(Green(t0.Root.Members[1]), Green(t1.Root.Members[1]));
            var local = Assert.IsType<LocalFunctionStatementSyntax>(Assert.IsType<MethodDeclarationSyntax>(cls.Members[0]).Body.Statements[0]);
            Assert.Equal("RETURN n * 2 + 1\r\n", local.Body.Statements[1].ToString());

            // inside the IF of the local function, and inside the local procedure of the function
            var t2 = Edit(t0, LocalFunctionClass.IndexOf("RETURN n\r\n", StringComparison.Ordinal) + 8, 0, "x");
            Assert.Equal(XsReparseOutcome.IncrementalMember, t2.LastReparseOutcome);
            AssertEqualsFullParse(t2, Opt);
            var t3 = Edit(t0, LocalFunctionClass.IndexOf("? 1", StringComparison.Ordinal) + 3, 0, "2");
            Assert.Equal(XsReparseOutcome.Incremental, t3.LastReparseOutcome);
            AssertEqualsFullParse(t3, Opt);
            Assert.Same(Green(t0.Root.Members[0]), Green(t3.Root.Members[0]));
        }

        private const string BlockLambdaClass =
            "CLASS C\r\n" +
            "    METHOD M() AS VOID\r\n" +
            "        VAR f := { n AS INT =>\r\n" +
            "            IF n > 10\r\n" +
            "                RETURN n\r\n" +
            "            ENDIF\r\n" +
            "            RETURN n * 2\r\n" +
            "        }\r\n" +
            "        ? f(2)\r\n" +
            "    METHOD N() AS VOID\r\n" +
            "        RETURN\r\n" +
            "END CLASS\r\n";

        /// <summary>
        /// Typing inside a block lambda's statements re-parses the enclosing method only; deleting its closing '}' line
        /// (the block then ends at the next METHOD) and typing a '}' in front of a statement of the block equal a full parse.
        /// </summary>
        [Fact]
        public void Edit_InsideBlockLambda()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(BlockLambdaClass), Opt);
            Assert.Empty(t0.GetParseDiagnostics());
            var t1 = Edit(t0, BlockLambdaClass.IndexOf("n * 2", StringComparison.Ordinal) + 5, 0, " + 1");
            Assert.Equal(XsReparseOutcome.IncrementalMember, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Opt);
            var cls = Assert.IsType<TypeDeclarationSyntax>(t1.Root.Members.Single());
            Assert.Same(Green(Assert.IsType<TypeDeclarationSyntax>(t0.Root.Members.Single()).Members[1]), Green(cls.Members[1]));

            var t2 = Edit(t0, BlockLambdaClass.IndexOf("        }\r\n", StringComparison.Ordinal), "        }\r\n".Length, "");
            AssertEqualsFullParse(t2, Opt);
            Assert.Equal(2, Assert.IsType<TypeDeclarationSyntax>(t2.Root.Members.Single()).Members.Count);
            var t3 = Edit(t0, BlockLambdaClass.IndexOf("RETURN n * 2", StringComparison.Ordinal), 0, "}\r\n");
            AssertEqualsFullParse(t3, Opt);
            Assert.Equal(2, Assert.IsType<TypeDeclarationSyntax>(t3.Root.Members.Single()).Members.Count);
        }

        private const string LocalFunctionBeforeNestedType =
            "CLASS Outer\r\n" +
            "    METHOD M() AS VOID\r\n" +
            "        LOCAL FUNCTION F() AS INT\r\n" +
            "            RETURN 1\r\n" +
            "        END FUNCTION\r\n" +
            "        ? F()\r\n" +
            "    CLASS Inner\r\n" +
            "    END CLASS\r\n" +
            "    METHOD N() AS VOID\r\n" +
            "END CLASS\r\n";

        /// <summary>
        /// The nested-type scan counts the LOCAL FUNCTION lines (XsLanguageParser.TypeScanEvents): edits that add or remove a local
        /// function's first or END line in front of a nested type give the tree of a full parse.
        /// </summary>
        [Theory]
        [InlineData("        LOCAL FUNCTION F() AS INT\r\n", "")]
        [InlineData("        END FUNCTION\r\n", "")]
        [InlineData("        ? F()\r\n", "        END FUNCTION\r\n")]
        [InlineData("        ? F()\r\n", "        LOCAL PROCEDURE P()\r\n")]
        [InlineData("        LOCAL FUNCTION F() AS INT\r\n", "        ASYNC LOCAL FUNCTION F() AS INT\r\n")]
        public void Edit_LocalFunctionBeforeNestedType_EqualsFullParse(string line, string replacement)
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(LocalFunctionBeforeNestedType), TestParser.VO);
            Assert.Empty(t0.GetParseDiagnostics());
            Assert.Equal(3, Assert.IsType<TypeDeclarationSyntax>(t0.Root.Members.Single()).Members.Count);
            var t1 = Edit(t0, LocalFunctionBeforeNestedType.IndexOf(line, StringComparison.Ordinal), line.Length, replacement);
            AssertEqualsFullParse(t1, TestParser.VO);
        }

        /// <summary>Removing the END FUNCTION / END PROCEDURE of a local function gives the tree of a full parse; the members stay.</summary>
        [Theory]
        [InlineData("        END FUNCTION\r\n")]
        [InlineData("    END PROCEDURE\r\n")]
        [InlineData("            ENDIF\r\n")]
        public void Edit_DeleteLocalEndFunction_EqualsFullParse(string line)
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(LocalFunctionClass), Opt);
            var t1 = Edit(t0, LocalFunctionClass.IndexOf(line, StringComparison.Ordinal), line.Length, "");
            AssertEqualsFullParse(t1, Opt);
            Assert.Equal(2, t1.Root.Members.Count);
            Assert.Equal(2, Assert.IsType<TypeDeclarationSyntax>(t1.Root.Members[0]).Members.Count);
            // and typing it back
            var t2 = Edit(t1, LocalFunctionClass.IndexOf(line, StringComparison.Ordinal), 0, line);
            AssertEqualsFullParse(t2, Opt);
            Assert.Equal(TreeDump.Full(t0.Root), TreeDump.Full(t2.Root));
        }

        private static readonly XSharpParseOptions Xpp = ParserXppClassTests.XppOptions;

        private const string XppClassFile =
            "FUNCTION Start() AS INT\r\n    RETURN 0\r\n\r\n" +
            "CLASS Foo FROM Bar\r\nEXPORTED:\r\n    VAR x\r\n    METHOD Init\r\n" +
            "    INLINE METHOD Show()\r\n        LOCAL a := 1\r\n        RETURN a\r\n" +
            "    INLINE METHOD Hide()\r\n        RETURN NIL\r\n" +
            "ENDCLASS\r\n\r\n" +
            "METHOD Foo:Init()\r\n    ::x := 1\r\n    RETURN SELF\r\n\r\n" +
            "FUNCTION After() AS INT\r\n    RETURN 9\r\n";

        /// <summary>
        /// Deleting the ENDCLASS of an XBase++ class (it then ends at the file-level METHOD Foo:Init) and typing it back give
        /// the tree of a full parse after each edit, in both modes (Compiler mode reports the missing ENDCLASS).
        /// </summary>
        [Theory]
        [InlineData(false)]
        [InlineData(true)]
        public void Incremental_XppClass_EndClassDeletedAndRetyped(bool compiler)
        {
            var mode = compiler ? XsParseMode.Compiler : XsParseMode.Ide;
            var t0 = XsSyntaxTree.ParseText(SourceText.From(XppClassFile), Xpp, mode);
            int at = XppClassFile.IndexOf("ENDCLASS", StringComparison.Ordinal);
            var t1 = Edit(t0, at, "ENDCLASS".Length, "");
            AssertEqualsFullParse(t1, Xpp);
            Assert.Equal(TreeDump.Shape(XsSyntaxTree.ParseText(t1.Text, Xpp, mode).Root), TreeDump.Shape(t1.Root));
            Assert.Equal(new[] { XsSyntaxKind.FunctionDeclaration, XsSyntaxKind.XppClassDeclaration, XsSyntaxKind.XppMethod, XsSyntaxKind.FunctionDeclaration },
                t1.Root.Members.Select(m => m.Kind()));
            // typed back letter by letter: "E", ..., "ENDCLAS" are no ENDCLASS, the last letter closes the class again
            var t = t1;
            foreach (char c in "ENDCLASS")
            {
                t = Edit(t, at + (t.Text.Length - t1.Text.Length), 0, c.ToString());
                AssertEqualsFullParse(t, Xpp);
            }
            Assert.Equal(TreeDump.Full(t0.Root), TreeDump.Full(t.Root));
        }

        /// <summary>
        /// Typing into an inline method body gives the tree of a full parse. The XBase++ class is no incremental container (its
        /// members are not reused one by one): the class is re-parsed as one top-level entity, every other entity is reused.
        /// </summary>
        [Fact]
        public void Incremental_XppInlineBodyEdit()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(XppClassFile), Xpp);
            var t1 = Edit(t0, XppClassFile.IndexOf("a := 1", StringComparison.Ordinal) + 1, 0, "b");
            Assert.Equal(XsReparseOutcome.Incremental, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Xpp);
            Assert.Equal(TreeDump.Shape(XsSyntaxTree.ParseText(t1.Text, Xpp).Root), TreeDump.Shape(t1.Root));
            Assert.Same(Green(t0.Root.Members[0]), Green(t1.Root.Members[0]));
            Assert.NotSame(Green(t0.Root.Members[1]), Green(t1.Root.Members[1]));
            Assert.Same(Green(t0.Root.Members[2]), Green(t1.Root.Members[2]));
            Assert.Same(Green(t0.Root.Members[3]), Green(t1.Root.Members[3]));
        }

        /// <summary>
        /// Whether a CLASS is an XBase++ class is decided by a forward scan (IsXppClassAt) that can run beyond the class into a
        /// later entity when the class has no end line. A token that decides it (INLINE, a visibility section, ENDCLASS, END CLASS)
        /// typed into or deleted from that later entity changes the class: the reparse must give the tree of a full parse.
        /// </summary>
        [Theory]
        [InlineData("\r\n    INLINE", "RETURN 1")]
        [InlineData("\r\nEXPORTED:", "RETURN 1")]
        [InlineData("\r\nENDCLASS", "RETURN 1")]
        [InlineData("\r\n    x := HIDDEN:y", "RETURN 1")]
        [InlineData("\r\n    INLINE", "RETURN 2")]
        [InlineData("\r\n    x := HIDDEN:y", "RETURN 2")]
        public void Incremental_XppClassDecidedInLaterEntity_EqualsFullParse(string decisive, string behind)
        {
            var src = "CLASS Foo\r\n    VAR a\r\n\r\nFUNCTION F() AS INT\r\n    RETURN 1\r\n\r\nFUNCTION G() AS INT\r\n    RETURN 2\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Xpp);
            Assert.Equal(XsSyntaxKind.ClassDeclaration, t0.Root.Members[0].Kind());
            int at = src.IndexOf(behind, StringComparison.Ordinal) + behind.Length;
            var t1 = Edit(t0, at, 0, decisive);
            Assert.Equal(XsSyntaxKind.XppClassDeclaration, XsSyntaxTree.ParseText(t1.Text, Xpp).Root.Members[0].Kind());
            AssertEqualsFullParse(t1, Xpp);
            var t2 = Edit(t1, at, decisive.Length, "");
            AssertEqualsFullParse(t2, Xpp);
            Assert.Equal(TreeDump.Full(t0.Root), TreeDump.Full(t2.Root));
        }

        /// <summary>
        /// An END-less CLASS inside a container in front of the edit (a namespace that does not contain the position) is
        /// decided by the same forward scan (IsXppClassAt does not stop at END NAMESPACE). A deciding token typed into a later
        /// FUNCTION changes it: the reparse must give the tree of a full parse. The STRUCTURE and INTERFACE rows are guards: an
        /// END-less CLASS cannot stay nested in them (the nested-type scan takes their END line as unbalanced, so the CLASS line
        /// ends the outer type and the class is its sibling), but a later change of that rule must not break the reparse.
        /// </summary>
        [Theory]
        [InlineData("BEGIN NAMESPACE N\r\n", "END NAMESPACE\r\n", "\r\n    INLINE")]
        [InlineData("BEGIN NAMESPACE N\r\n", "END NAMESPACE\r\n", "\r\nEXPORTED:")]
        [InlineData("BEGIN NAMESPACE N\r\n", "END NAMESPACE\r\n", "\r\nENDCLASS")]
        [InlineData("BEGIN NAMESPACE N\r\nBEGIN NAMESPACE M\r\n", "END NAMESPACE\r\nEND NAMESPACE\r\n", "\r\n    INLINE")]
        [InlineData("BEGIN NAMESPACE N\r\nSTRUCTURE S\r\n", "END STRUCTURE\r\nEND NAMESPACE\r\n", "\r\nEXPORTED:")]
        [InlineData("STRUCTURE S\r\n", "END STRUCTURE\r\n", "\r\n    INLINE")]
        [InlineData("STRUCTURE S\r\n", "END STRUCTURE\r\n", "\r\nEXPORTED:")]
        [InlineData("INTERFACE I\r\n", "END INTERFACE\r\n", "\r\n    INLINE")]
        [InlineData("INTERFACE I\r\n", "END INTERFACE\r\n", "\r\nENDCLASS")]
        public void Incremental_XppClassInContainerDecidedInLaterEntity_EqualsFullParse(string open, string close, string decisive)
        {
            var src = open + "CLASS Foo\r\n    VAR a\r\nMETHOD M()\r\n    RETURN NIL\r\n" + close + "\r\nFUNCTION F() AS INT\r\n    RETURN 1\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Xpp);
            AssertEqualsFullParse(t0, Xpp);
            int at = src.IndexOf("RETURN 1", StringComparison.Ordinal) + "RETURN 1".Length;
            var t1 = Edit(t0, at, 0, decisive);
            // the full parse turns Foo into an XBase++ class
            Assert.DoesNotContain(t0.Root.DescendantNodes(), n => n is XppClassDeclarationSyntax);
            Assert.Contains(XsSyntaxTree.ParseText(t1.Text, Xpp).Root.DescendantNodes(), n => n is XppClassDeclarationSyntax);
            AssertEqualsFullParse(t1, Xpp);
            var t2 = Edit(t1, at, decisive.Length, "");
            AssertEqualsFullParse(t2, Xpp);
            Assert.Equal(TreeDump.Full(t0.Root), TreeDump.Full(t2.Root));
        }

        /// <summary>
        /// The XPP scan events of a token range look at no token behind its end, so the new slice (which goes on behind
        /// the boundary) and the relexed old range (which ends there) compare alike: a visibility word as the last token of the range
        /// gives no section event even when ':' follows behind the end.
        /// </summary>
        [Fact]
        public void XppClassScanEvents_BoundedAtRangeEnd()
        {
            var tokens = XsTokenAdapter.Lex("x := HIDDEN:y\r\n", Xpp);
            int hidden = tokens.IndexOf(tokens.First(t => t.Kind == XsSyntaxKind.HIDDEN));
            Assert.Equal(XsSyntaxKind.COLON, tokens[hidden + 1].Kind);
            Assert.Empty(XsLanguageParser.XppClassScanEvents(tokens, hidden + 1, Xpp));
            Assert.Equal(new[] { (int)XsSyntaxKind.COLON }, XsLanguageParser.XppClassScanEvents(tokens, hidden + 2, Xpp));
        }

        /// <summary>Edits behind an XBase++ class with its ENDCLASS stay incremental (the class decided inside itself).</summary>
        [Fact]
        public void Incremental_EditBehindClosedXppClass_StaysIncremental()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(XppClassFile), Xpp);
            var t1 = Edit(t0, XppClassFile.IndexOf("RETURN 9", StringComparison.Ordinal) + "RETURN 9".Length, 0, " INLINE");
            Assert.Equal(XsReparseOutcome.Incremental, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Xpp);
        }

        private static readonly XSharpParseOptions Fox = ParserFoxClassTests.FoxOptions;

        private const string FoxClassFile =
            "FUNCTION Start() AS INT\r\n    RETURN 0\r\n\r\n" +
            "DEFINE CLASS Foo AS Custom\r\n    nCount = 0\r\n" +
            "    PROCEDURE Init\r\n        LOCAL a := 1\r\n        RETURN a\r\n    ENDPROC\r\n" +
            "    FUNCTION Show() AS INT\r\n        RETURN 1\r\n    ENDFUNC\r\n" +
            "ENDDEFINE\r\n\r\n" +
            "PROCEDURE Helper\r\n    RETURN\r\n\r\n" +
            "DEFINE CLASS Bar AS Custom\r\n    nX = 1\r\nENDDEFINE\r\n\r\n" +
            "FUNCTION After() AS INT\r\n    RETURN 9\r\n";

        /// <summary>
        /// Deleting the ENDDEFINE of a FoxPro class (it then keeps the file-level PROCEDURE Helper as a method and ends
        /// at the next DEFINE CLASS) and typing it back letter by letter give the tree of a full parse after each edit, in
        /// both modes (Compiler mode reports the missing ENDDEFINE). The delete falls back to a full parse: the old class end plus the
        /// delta lies inside the line break that is left behind (TokenBoundaryMismatch), and the class runs beyond its old end anyway.
        /// Each letter typed back re-parses the class alone (Incremental), the last one too: the class and Helper come out of the range.
        /// </summary>
        [Theory]
        [InlineData(false)]
        [InlineData(true)]
        public void Incremental_FoxClass_EndDefineDeletedAndRetyped(bool compiler)
        {
            var mode = compiler ? XsParseMode.Compiler : XsParseMode.Ide;
            var t0 = XsSyntaxTree.ParseText(SourceText.From(FoxClassFile), Fox, mode);
            Assert.Equal(new[] { XsSyntaxKind.FunctionDeclaration, XsSyntaxKind.FoxClassDeclaration, XsSyntaxKind.ProcedureDeclaration,
                XsSyntaxKind.FoxClassDeclaration, XsSyntaxKind.FunctionDeclaration }, t0.Root.Members.Select(m => m.Kind()));
            int at = FoxClassFile.IndexOf("ENDDEFINE", StringComparison.Ordinal);
            var t1 = Edit(t0, at, "ENDDEFINE".Length, "");
            Assert.Equal(XsReparseOutcome.TokenBoundaryMismatch, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Fox);
            Assert.Equal(new[] { XsSyntaxKind.FunctionDeclaration, XsSyntaxKind.FoxClassDeclaration, XsSyntaxKind.FoxClassDeclaration, XsSyntaxKind.FunctionDeclaration },
                t1.Root.Members.Select(m => m.Kind()));
            // typed back letter by letter: "E", ..., "ENDDEFIN" are class variable lines, the last letter closes the class again
            var t = t1;
            var outcomes = new List<string>();
            foreach (char c in "ENDDEFINE")
            {
                t = Edit(t, at + (t.Text.Length - t1.Text.Length), 0, c.ToString());
                outcomes.Add(t.LastReparseOutcome.ToString());
                AssertEqualsFullParse(t, Fox);
            }
            Assert.Equal(TreeDump.Full(t0.Root), TreeDump.Full(t.Root));
            // the outcome of every step
            Assert.Equal(Enumerable.Repeat(nameof(XsReparseOutcome.Incremental), "ENDDEFINE".Length), outcomes);
        }

        /// <summary>
        /// Typing into a FoxPro method body gives the tree of a full parse. The FoxPro class is no
        /// incremental container: it is re-parsed as one top-level entity, every other entity is reused.
        /// </summary>
        [Fact]
        public void Incremental_FoxMethodBodyEdit()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(FoxClassFile), Fox);
            var t1 = Edit(t0, FoxClassFile.IndexOf("a := 1", StringComparison.Ordinal) + 1, 0, "b");
            Assert.Equal(XsReparseOutcome.Incremental, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Fox);
            Assert.Same(Green(t0.Root.Members[0]), Green(t1.Root.Members[0]));
            Assert.NotSame(Green(t0.Root.Members[1]), Green(t1.Root.Members[1]));
            for (int i = 2; i < t0.Root.Members.Count; i++)
            {
                Assert.Same(Green(t0.Root.Members[i]), Green(t1.Root.Members[i]));
            }
        }

        /// <summary>
        /// A FoxPro class without ENDDEFINE ends at a type keyword
        /// line only because the nested-type scan from its start finds no ENDDEFINE, and that scan does not stop at FUNCTION (a FoxPro
        /// method) or behind the type. An ENDDEFINE typed into a later FUNCTION, also inside a namespace, turns the class into one with
        /// its end line that holds the type and the FUNCTION: the reparse must give the tree of a full parse, and deleting the line again
        /// gives the old tree. A FUNCTION in the namespace falls back to the namespace as a whole (Incremental; IncrementalMember for the
        /// inner one of two namespaces), a top-level one to a full parse (TypeScanChanged). <paramref name="removeOutcome"/>
        /// is the outcome of deleting the line again; the rows with a type typed behind the END-less class (a CLASS with its END CLASS,
        /// another DEFINE CLASS) change the scan events but not Foo (<paramref name="fooHoldsBar"/> false): Foo still ends at CLASS Bar.
        /// Typed at top level they fall back (TypeScanChanged), inside a namespace the namespace is re-parsed (Incremental). Deleting
        /// them again spans two entities (the typed line ended F) at top level (NoContainingEntity); deleting an end line again re-parses
        /// Foo, which now contains it (Incremental, or IncrementalMember inside a namespace).
        /// </summary>
        [Theory]
        [InlineData("", "", "\r\nENDDEFINE", true, nameof(XsReparseOutcome.TypeScanChanged), nameof(XsReparseOutcome.Incremental))]
        [InlineData("", "", "\r\nEND DEFINE", true, nameof(XsReparseOutcome.TypeScanChanged), nameof(XsReparseOutcome.Incremental))]
        [InlineData("BEGIN NAMESPACE N\r\n", "END NAMESPACE\r\n", "\r\nENDDEFINE", true, nameof(XsReparseOutcome.Incremental), nameof(XsReparseOutcome.IncrementalMember))]
        [InlineData("BEGIN NAMESPACE N\r\nBEGIN NAMESPACE M\r\n", "END NAMESPACE\r\nEND NAMESPACE\r\n", "\r\nENDDEFINE", true,
            nameof(XsReparseOutcome.IncrementalMember), nameof(XsReparseOutcome.IncrementalMember))]
        [InlineData("", "", "\r\nCLASS X\r\nEND CLASS", false, nameof(XsReparseOutcome.TypeScanChanged), nameof(XsReparseOutcome.NoContainingEntity))]
        [InlineData("", "", "\r\nDEFINE CLASS X AS Custom", false, nameof(XsReparseOutcome.TypeScanChanged), nameof(XsReparseOutcome.NoContainingEntity))]
        [InlineData("BEGIN NAMESPACE N\r\n", "END NAMESPACE\r\n", "\r\nCLASS X\r\nEND CLASS", false, nameof(XsReparseOutcome.Incremental), nameof(XsReparseOutcome.Incremental))]
        [InlineData("BEGIN NAMESPACE N\r\n", "END NAMESPACE\r\n", "\r\nDEFINE CLASS X AS Custom", false, nameof(XsReparseOutcome.Incremental), nameof(XsReparseOutcome.Incremental))]
        public void Incremental_FoxClassInNamespace_DecidedByLaterEntity(string open, string close, string decisive, bool fooHoldsBar,
            string outcome, string removeOutcome)
        {
            var src = open + "DEFINE CLASS Foo AS Custom\r\n    nCount = 0\r\nCLASS Bar\r\nEND CLASS\r\nFUNCTION F() AS INT\r\n    RETURN 1\r\n" + close +
                "\r\nFUNCTION G() AS INT\r\n    RETURN 2\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Fox);
            AssertEqualsFullParse(t0, Fox);
            Assert.Empty(t0.Root.DescendantNodes().OfType<FoxClassDeclarationSyntax>().Single().Members.OfType<TypeDeclarationSyntax>());
            int at = src.IndexOf("RETURN 1", StringComparison.Ordinal) + "RETURN 1".Length;
            var t1 = Edit(t0, at, 0, decisive);
            // with an end line typed, the full parse makes Bar and F members of Foo; with a type typed, Foo still ends at CLASS Bar
            var foo = XsSyntaxTree.ParseText(t1.Text, Fox).Root.DescendantNodes().OfType<FoxClassDeclarationSyntax>().First();
            Assert.Equal(fooHoldsBar ? new[] { XsSyntaxKind.FoxField, XsSyntaxKind.ClassDeclaration, XsSyntaxKind.FoxMethod } : new[] { XsSyntaxKind.FoxField },
                foo.Members.Select(m => m.Kind()));
            AssertEqualsFullParse(t1, Fox);
            var t2 = Edit(t1, at, decisive.Length, "");
            AssertEqualsFullParse(t2, Fox);
            Assert.Equal((outcome, removeOutcome), (t1.LastReparseOutcome.ToString(), t2.LastReparseOutcome.ToString()));
            Assert.Equal(TreeDump.Full(t0.Root), TreeDump.Full(t2.Root));
        }

        /// <summary>
        /// Guard: a FoxPro class without ENDDEFINE inside an earlier namespace cannot be decided behind END NAMESPACE
        /// (every scan stops there), but the "may the scan reach" check looks into earlier namespaces anyway (as the XPP one does): the edit gives the tree of a full parse.
        /// </summary>
        [Fact]
        public void Incremental_FoxClassInEarlierNamespace_EqualsFullParse()
        {
            var src = "BEGIN NAMESPACE N\r\nDEFINE CLASS Foo AS Custom\r\n    nCount = 0\r\nEND NAMESPACE\r\n\r\nCLASS Bar\r\nEND CLASS\r\n\r\nFUNCTION G() AS INT\r\n    RETURN 2\r\n";
            var t0 = XsSyntaxTree.ParseText(SourceText.From(src), Fox);
            int at = src.IndexOf("RETURN 2", StringComparison.Ordinal) + "RETURN 2".Length;
            var t1 = Edit(t0, at, 0, "\r\nENDDEFINE");
            Assert.Equal(XsReparseOutcome.TypeScanChanged, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Fox);
        }

        /// <summary>
        /// The FoxPro scan events of a token range look at no token behind its end (as the XPP ones do):
        /// an attribute line as the last line of the range gives no class end event even when ENDDEFINE follows behind the end.
        /// </summary>
        [Fact]
        public void FoxClassScanEvents_BoundedAtRangeEnd()
        {
            var tokens = XsTokenAdapter.Lex("[Obsolete]\r\nENDDEFINE\r\n", Fox);
            int endDefine = tokens.IndexOf(tokens.First(t => t.Kind == XsSyntaxKind.ENDDEFINE));
            Assert.Empty(XsLanguageParser.FoxClassScanEvents(tokens, endDefine, Fox));
            Assert.NotEmpty(XsLanguageParser.FoxClassScanEvents(tokens, tokens.Length, Fox));
        }

        /// <summary>Edits behind a FoxPro class with its ENDDEFINE stay incremental (the class decided inside itself).</summary>
        [Fact]
        public void Incremental_EditBehindClosedFoxClass_StaysIncremental()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(FoxClassFile), Fox);
            var t1 = Edit(t0, FoxClassFile.IndexOf("RETURN 9", StringComparison.Ordinal) + "RETURN 9".Length, 0, "\r\nENDDEFINE");
            Assert.Equal(XsReparseOutcome.Incremental, t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, Fox);
        }

        /// <summary>
        /// Seeded random edits over the FoxPro corpus files only, including FoxPro class words at line starts. Each
        /// gives the tree of a full parse.
        /// </summary>
        [Theory, MemberData(nameof(Corpus.FoxRandomEdits), MemberType = typeof(Corpus))]
        public void Incremental_FoxRandomEdit_EqualsFullParse(string path, int pos, int del, string ins)
        {
            var options = Corpus.OptionsFor(path);
            Assert.Equal(XSharpDialect.FoxPro, options.Dialect);
            var t1 = Edit(Corpus.BaseTree(path), pos, del, ins);
            // the outcomes are counted (Artifacts/parser-spike/incremental-random-edits-foxpro.json); the last row
            // checks that the theory exercises the incremental path, not only fallbacks
            var outcomes = Corpus.RecordFoxRandomEdit(t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, options);
            if (outcomes != null)
            {
                Assert.Contains(outcomes, pair => pair.Key.IsIncremental() && pair.Value > 0);
            }
        }

        /// <summary>
        /// True for an edit that Roslyn's SourceText.WithChanges cannot apply: only a line feed is left behind the edit, and the
        /// edit puts a carriage return in front of it. CompositeText then joins the two to one line break and takes the empty rest
        /// of the text with GetSubText; the constructor of SubText rejects a start at the end of the text
        /// (ArgumentOutOfRangeException). No X# code has run at that point, so there is nothing to compare.
        /// </summary>
        private static bool IsRejectedByRoslynText(SourceText text, int pos, int del, string ins)
            => pos + del == text.Length - 1 && text[text.Length - 1] == '\n' && ins.EndsWith("\r", StringComparison.Ordinal);

        [Theory, MemberData(nameof(Corpus.RandomEdits), MemberType = typeof(Corpus))]
        public void Incremental_RandomEdit_EqualsFullParse(string path, int pos, int del, string ins)
        {
            var options = Corpus.OptionsFor(path);
            var t0 = Corpus.BaseTree(path);
            if (IsRejectedByRoslynText(t0.Text, pos, del, ins))
            {
                Corpus.RecordRandomEdit(null);
                return;
            }
            var t1 = Edit(t0, pos, del, ins);
            Corpus.RecordRandomEdit(t1.LastReparseOutcome);
            AssertEqualsFullParse(t1, options);
        }

        /// <summary>
        /// Seeded random edits over the XPP corpus files only (the stride sample of <see cref="Corpus.RandomEdits"/>
        /// hardly hits them), including XPP class words at line starts. Each gives the tree of a full parse.
        /// </summary>
        [Theory, MemberData(nameof(Corpus.XppRandomEdits), MemberType = typeof(Corpus))]
        public void Incremental_XppRandomEdit_EqualsFullParse(string path, int pos, int del, string ins)
        {
            var options = Corpus.OptionsFor(path);
            Assert.Equal(XSharpDialect.XPP, options.Dialect);
            var t1 = Edit(Corpus.BaseTree(path), pos, del, ins);
            AssertEqualsFullParse(t1, options);
        }
    }
}
