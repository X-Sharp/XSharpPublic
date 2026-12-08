//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using XSharp.Syntax.Ide;
using Xunit;
using G = XSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The skim mode of the parser (the walker parse without member bodies): with <c>skipBodies</c> an Ide mode parse keeps
    /// the tokens of every entity body as they are, in one <see cref="UnparsedStatementsSyntax"/>, and the body ends where the full
    /// parse ends it. Every test parses the same tokens twice, skimmed and in full, and compares the two trees.
    /// </summary>
    public class ParserSkimTests
    {
        private sealed class SkimResult
        {
            public XsSyntaxTree Skimmed = null!;
            public XsSyntaxTree Full = null!;
            public int SkippedBodies;
            public int FullBodies;
        }

        /// <summary>
        /// Lexes <paramref name="source"/> once (VO) and parses the tokens with and without <c>skipBodies</c>; with
        /// <paramref name="udcRules"/> both parsers get the oracle of the file's UDC rule set (Ide mode: a line that a #command rule
        /// claims is read as a UDC line).
        /// </summary>
        private static SkimResult Parse(string source, XsParseMode mode, bool udcRules = false)
        {
            var options = TestParser.VO;
            var tokens = G.XsTokenAdapter.LexFile(source, options, "", out _, out _, out var memvarsAt, out var starts, collectDirectives: udcRules);
            // The parser asks the oracle of the file's rule set (built from the directive starts)
            var udc = starts == null ? null : G.XsUdcOracle.Resolve(SourceText.From(source), options, "", starts, G.XsUdcRulesMode.Build).Oracle;
            var parser = new G.XsLanguageParser(tokens, options, mode, memvarsAt, udc, skipBodies: true);
            var skimmed = XsSyntaxTree.Create(parser.ParseCompilationUnit(), SourceText.From(source), options, "", mode);
            var full = XsSyntaxTree.Create(new G.XsLanguageParser(tokens, options, mode, memvarsAt, udc).ParseCompilationUnit(), SourceText.From(source), options, "", mode);
            return new SkimResult { Skimmed = skimmed, Full = full, SkippedBodies = parser.SkippedBodies, FullBodies = parser.FullBodies };
        }

        private static List<MemberDeclarationSyntax> Members(XsSyntaxTree tree)
            => tree.Root.DescendantNodes().OfType<MemberDeclarationSyntax>().ToList();

        /// <summary>The body that ParseEntityBody parses: function, procedure, method, access, assign, constructor, destructor, operator.</summary>
        private static StatementBlockSyntax? EntityBody(MemberDeclarationSyntax member) => member switch
        {
            FunctionDeclarationSyntax f => f.Body,
            MethodDeclarationSyntax m => m.Body,
            ConstructorDeclarationSyntax c => c.Body,
            DestructorDeclarationSyntax d => d.Body,
            OperatorDeclarationSyntax o => o.Body,
            _ => null,
        };

        /// <summary>
        /// Parses <paramref name="source"/> skimmed and in full and checks: (a) the skimmed tree is lossless; (b) every entity body
        /// has the full parse's full span and text, and is empty or one UnparsedStatementsSyntax (a body with a local function, and
        /// every body in Compiler mode, is a normal parse: no UnparsedStatementsSyntax); (c) the members (kinds and full spans) are
        /// the full parse's; (d) the counters are <paramref name="skipped"/> and <paramref name="full"/>, and in Ide mode they add
        /// up to the number of entity bodies.
        /// </summary>
        private static SkimResult AssertSkim(string source, int skipped, int full = 0, XsParseMode mode = XsParseMode.Ide, bool udcRules = false)
        {
            var r = Parse(source, mode, udcRules);
            // (a)
            Assert.Equal(source, r.Skimmed.Root.ToFullString());
            Assert.Equal(source, r.Full.Root.ToFullString());
            // (c)
            var skimmedMembers = Members(r.Skimmed);
            var fullMembers = Members(r.Full);
            Assert.Equal(fullMembers.Select(m => m.Kind() + " " + m.FullSpan), skimmedMembers.Select(m => m.Kind() + " " + m.FullSpan));
            // (b)
            int bodies = 0;
            for (int i = 0; i < fullMembers.Count; i++)
            {
                var fullBody = EntityBody(fullMembers[i]);
                if (fullBody == null)
                {
                    continue;
                }
                bodies++;
                var body = EntityBody(skimmedMembers[i])!;
                Assert.Equal(fullBody.FullSpan, body.FullSpan);
                Assert.Equal(fullBody.ToFullString(), body.ToFullString());
                if (mode == XsParseMode.Compiler || fullBody.DescendantNodes().OfType<LocalFunctionStatementSyntax>().Any())
                {
                    Assert.Empty(body.DescendantNodes().OfType<UnparsedStatementsSyntax>());
                }
                else if (fullBody.Statements.Count == 0)
                {
                    Assert.Empty(body.Statements);
                }
                else
                {
                    var unparsed = Assert.IsType<UnparsedStatementsSyntax>(Assert.Single(body.Statements));
                    Assert.Equal(fullBody.ToFullString(), unparsed.ToFullString());
                    Assert.DoesNotContain(unparsed.Tokens, t => t.Kind() == XsSyntaxKind.EndOfFileToken);
                }
            }
            Assert.Empty(r.Full.Root.DescendantNodes().OfType<UnparsedStatementsSyntax>());
            // (d)
            Assert.Equal(skipped, r.SkippedBodies);
            Assert.Equal(full, r.FullBodies);
            if (mode == XsParseMode.Ide)
            {
                Assert.Equal(bodies, r.SkippedBodies + r.FullBodies);
            }
            return r;
        }

        [Fact]
        public void Skim_Function()
        {
            AssertSkim(
                "FUNCTION Start() AS VOID\r\n"
                + "    LOCAL x AS INT\r\n"
                + "    x := 1\r\n"
                + "    IF x > 0\r\n"
                + "        ? x\r\n"
                + "    ENDIF\r\n"
                + "    RETURN\r\n"
                + "\r\n"
                + "PROCEDURE P()\r\n"
                + "    ? \"p\"\r\n"
                + "END PROCEDURE\r\n"
                + "FUNCTION G() AS INT\r\n"
                + "    RETURN 2\r\n",
                skipped: 3);
        }

        [Fact]
        public void Skim_MethodInClass()
        {
            AssertSkim(
                "CLASS Foo\r\n"
                + "    EXPORT x AS INT\r\n"
                + "    METHOD M1() AS VOID\r\n"
                + "        ? x\r\n"
                + "        RETURN\r\n"
                + "    METHOD M2(a AS INT) AS INT\r\n"
                + "        RETURN a\r\n"
                + "    END METHOD\r\n"
                + "END CLASS\r\n",
                skipped: 2);
        }

        [Fact]
        public void Skim_VoAccessAssign()
        {
            AssertSkim(
                "CLASS Foo\r\n"
                + "    EXPORT nValue\r\n"
                + "ACCESS Value CLASS Foo\r\n"
                + "    RETURN SELF:nValue\r\n"
                + "ASSIGN Value(n) CLASS Foo\r\n"
                + "    SELF:nValue := n\r\n"
                + "    RETURN\r\n"
                + "METHOD Init() CLASS Foo\r\n"
                + "    SELF:nValue := 0\r\n"
                + "    RETURN SELF\r\n",
                skipped: 3);
        }

        [Fact]
        public void Skim_Constructor()
        {
            AssertSkim(
                "CLASS Foo\r\n"
                + "    CONSTRUCTOR()\r\n"
                + "        SUPER()\r\n"
                + "        RETURN\r\n"
                + "    CONSTRUCTOR(n AS INT)\r\n"
                + "        SELF()\r\n"
                + "    END CONSTRUCTOR\r\n"
                + "    DESTRUCTOR()\r\n"
                + "        ? \"bye\"\r\n"
                + "END CLASS\r\n",
                skipped: 3);
        }

        [Fact]
        public void Skim_Operator()
        {
            AssertSkim(
                "STRUCTURE Money\r\n"
                + "    EXPORT Amount AS INT\r\n"
                + "    STATIC OPERATOR +(a AS Money, b AS Money) AS Money\r\n"
                + "        LOCAL r AS Money\r\n"
                + "        r:Amount := a:Amount + b:Amount\r\n"
                + "        RETURN r\r\n"
                + "    STATIC OPERATOR IMPLICIT(n AS INT) AS Money\r\n"
                + "        LOCAL r AS Money\r\n"
                + "        r:Amount := n\r\n"
                + "        RETURN r\r\n"
                + "END STRUCTURE\r\n",
                skipped: 2);
        }

        [Fact]
        public void Skim_EmptyBody()
        {
            var r = AssertSkim(
                "FUNCTION F() AS VOID\r\n"
                + "FUNCTION G() AS VOID\r\n"
                + "    RETURN\r\n",
                skipped: 2);
            var f = (FunctionDeclarationSyntax)Members(r.Skimmed)[0];
            Assert.Empty(f.Body.Statements);
        }

        /// <summary>No END line and no line break at the end: the body keeps every token up to the end-of-file token.</summary>
        [Fact]
        public void Skim_BodyToEndOfFile()
        {
            var r = AssertSkim(
                "FUNCTION F() AS VOID\r\n"
                + "    LOCAL x := 1 AS INT\r\n"
                + "    ? x // the end",
                skipped: 1);
            var f = (FunctionDeclarationSyntax)Members(r.Skimmed).Single();
            var unparsed = (UnparsedStatementsSyntax)f.Body.Statements.Single();
            Assert.Equal(r.Skimmed.Root.EndOfFileToken.FullSpan.Start, unparsed.FullSpan.End);
            Assert.EndsWith("? x // the end", unparsed.ToFullString());
        }

        /// <summary>
        /// A class-variable line behind a method ends the method body in a type: PRIVATE y AS STRING only there
        /// (inTypeMember), EXPORT x AS INT anywhere; STATIC LOCAL does not.
        /// </summary>
        [Fact]
        public void Skim_ClassVarEndsMethodBody()
        {
            var r = AssertSkim(
                "CLASS Foo\r\n"
                + "    METHOD M() AS VOID\r\n"
                + "        STATIC LOCAL n := 0 AS INT\r\n"
                + "        ? n\r\n"
                + "    PRIVATE y AS STRING\r\n"
                + "    METHOD N() AS VOID\r\n"
                + "        ? 2\r\n"
                + "    EXPORT x AS INT\r\n"
                + "END CLASS\r\n",
                skipped: 2);
            var methods = Members(r.Skimmed).OfType<MethodDeclarationSyntax>().ToList();
            Assert.Equal("        STATIC LOCAL n := 0 AS INT\r\n        ? n\r\n", methods[0].Body.ToFullString());
            Assert.Equal("        ? 2\r\n", methods[1].Body.ToFullString());
        }

        /// <summary>A FUNCTION line inside an open block lambda ends the body (the terminator stack), so does the scan.</summary>
        [Fact]
        public void Skim_BlockLambdaWithMemberKeywordLine()
        {
            var r = AssertSkim(
                "FUNCTION F() AS VOID\r\n"
                + "    LOCAL b := { =>\r\n"
                + "        ? 1\r\n"
                + "FUNCTION G() AS VOID\r\n"
                + "        ? 2\r\n"
                + "    }\r\n"
                + "    RETURN\r\n",
                skipped: 2);
            var f = (FunctionDeclarationSyntax)Members(r.Skimmed)[0];
            Assert.Equal("    LOCAL b := { =>\r\n        ? 1\r\n", f.Body.ToFullString());
        }

        /// <summary>Disabled text, comments and preprocessor lines in a body stay trivia; TreeScan finds the same items.</summary>
        [Fact]
        public void Skim_DisabledTextAndComments()
        {
            var r = AssertSkim(
                "FUNCTION F() AS VOID\r\n"
                + "    // a comment\r\n"
                + "    LOCAL x := 1 AS INT   /* a block\r\n"
                + "       comment */\r\n"
                + "#ifdef FOO\r\n"
                + "FUNCTION Hidden() AS VOID\r\n"
                + "    ? \"never\"\r\n"
                + "#endif\r\n"
                + "#define BAR 1\r\n"
                + "    ? x  // trailing\r\n"
                + "    RETURN\r\n"
                + "FUNCTION G() AS VOID\r\n"
                + "    RETURN\r\n",
                skipped: 2);
            var skimmed = TreeScan.Of(r.Skimmed).Items.Select(i => (i.Kind, i.Start, i.End)).ToList();
            var full = TreeScan.Of(r.Full).Items.Select(i => (i.Kind, i.Start, i.End)).ToList();
            Assert.Equal(full, skimmed);
            Assert.Contains(skimmed, i => i.Kind == XsSyntaxKind.DisabledTextTrivia);
            Assert.Contains(skimmed, i => i.Kind == XsSyntaxKind.PreprocessorLineTrivia);
            Assert.Contains(skimmed, i => i.Kind == XsSyntaxKind.SingleLineCommentTrivia);
            Assert.Contains(skimmed, i => i.Kind == XsSyntaxKind.MultiLineCommentTrivia);
        }

        /// <summary>The body with a local function is the full parse's; the other body is skimmed.</summary>
        [Fact]
        public void Skim_LocalFunctionBodyParsedInFull()
        {
            var r = AssertSkim(
                "FUNCTION F() AS INT\r\n"
                + "    ? 0\r\n"
                + "    LOCAL FUNCTION Twice(n AS INT) AS INT\r\n"
                + "        RETURN n * 2\r\n"
                + "    END FUNCTION\r\n"
                + "    RETURN Twice(2)\r\n"
                + "FUNCTION G() AS VOID\r\n"
                + "    ? 1\r\n"
                + "    RETURN\r\n",
                skipped: 1, full: 1);
            var f = (FunctionDeclarationSyntax)Members(r.Skimmed)[0];
            Assert.Contains(f.Body.Statements, s => s is LocalFunctionStatementSyntax);
        }

        /// <summary>Compiler mode ignores the flag: every body is the full parse's, the counters stay 0.</summary>
        [Fact]
        public void Skim_CompilerModeNeverSkims()
        {
            var r = AssertSkim(
                "FUNCTION F() AS VOID\r\n"
                + "    ? 1\r\n"
                + "    RETURN\r\n"
                + "CLASS Foo\r\n"
                + "    METHOD M() AS VOID\r\n"
                + "        ? 2\r\n"
                + "END CLASS\r\n",
                skipped: 0, full: 0, mode: XsParseMode.Compiler);
            Assert.Empty(r.Skimmed.Root.DescendantNodes().OfType<UnparsedStatementsSyntax>());
        }

        /// <summary>An IF without ENDIF: the FUNCTION line ends the body through the terminator stack, in the scan as in the full parse.</summary>
        [Fact]
        public void Skim_IfWithoutEndifBeforeFunction()
        {
            var r = AssertSkim(
                "FUNCTION F() AS VOID\r\n"
                + "    IF x\r\n"
                + "        ? 1\r\n"
                + "FUNCTION G() AS VOID\r\n"
                + "    RETURN\r\n",
                skipped: 2);
            var f = (FunctionDeclarationSyntax)Members(r.Skimmed)[0];
            Assert.Equal("    IF x\r\n        ? 1\r\n", f.Body.ToFullString());
        }

        /// <summary>A DO CASE without END CASE, a CASE branch still open: the FUNCTION line ends the body.</summary>
        [Fact]
        public void Skim_DoCaseWithoutEndCaseBeforeFunction()
        {
            var r = AssertSkim(
                "FUNCTION F() AS VOID\r\n"
                + "    DO CASE\r\n"
                + "    CASE x\r\n"
                + "        ? 1\r\n"
                + "    OTHERWISE\r\n"
                + "        ? 2\r\n"
                + "FUNCTION G() AS VOID\r\n"
                + "    RETURN\r\n",
                skipped: 2);
            var f = (FunctionDeclarationSyntax)Members(r.Skimmed)[0];
            Assert.Equal("    DO CASE\r\n    CASE x\r\n        ? 1\r\n    OTHERWISE\r\n        ? 2\r\n", f.Body.ToFullString());
        }

        /// <summary>Blank lines and lines of a lone ';' in a body (empty statements, line continuation): the scan ends where the full parse does.</summary>
        [Fact]
        public void Skim_BlankAndSemicolonOnlyLines()
        {
            var r = AssertSkim(
                "FUNCTION F() AS VOID\r\n"
                + "\r\n"
                + "    ;\r\n"
                + "    ? 1\r\n"
                + "    ;\r\n"
                + "\r\n"
                + "    ? 2 ;\r\n"
                + "\r\n"
                + "FUNCTION G() AS VOID\r\n"
                + "    ;\r\n"
                + "FUNCTION H() AS VOID\r\n"
                + "    RETURN\r\n",
                skipped: 3);
        }

        /// <summary>A local function nested in an IF of the body: the scan finds it at its statement start; the body is the full parse's.</summary>
        [Fact]
        public void Skim_LocalFunctionInsideIf()
        {
            var r = AssertSkim(
                "FUNCTION F() AS INT\r\n"
                + "    IF TRUE\r\n"
                + "        LOCAL FUNCTION Twice(n AS INT) AS INT\r\n"
                + "            RETURN n * 2\r\n"
                + "        END FUNCTION\r\n"
                + "        ? Twice(1)\r\n"
                + "    ENDIF\r\n"
                + "    RETURN 0\r\n",
                skipped: 0, full: 1);
            Assert.Single(r.Skimmed.Root.DescendantNodes().OfType<LocalFunctionStatementSyntax>());
        }

        /// <summary>
        /// A one-line member with a syntax error whose first line a #command rule claims is rewound and re-read as a UDC member
        /// (METHOD Bad( under #command METHOD). The empty body that the first read skimmed is not a body of the final tree: the counters
        /// are taken back with the rewind (SkippedBodies + FullBodies is the number of entity bodies of the tree).
        /// </summary>
        [Fact]
        public void Skim_CountersSurviveUdcMemberRewind()
        {
            var r = AssertSkim(
                "#command METHOD <x> => QOut(<x>)\r\n"
                + "CLASS Foo\r\n"
                + "    METHOD Bad(\r\n"
                + "    METHOD Good() AS VOID\r\n"
                + "        ? 1\r\n"
                + "END CLASS\r\n",
                skipped: 1, udcRules: true);
            Assert.Single(Members(r.Skimmed).OfType<UdcMemberDeclarationSyntax>());
        }

        private const string TwoFunctions =
            "FUNCTION F() AS VOID\r\n"
            + "    ? 1\r\n"
            + "    RETURN\r\n"
            + "FUNCTION G() AS INT\r\n"
            + "    LOCAL FUNCTION Twice(n AS INT) AS INT\r\n"
            + "        RETURN n * 2\r\n"
            + "    END FUNCTION\r\n"
            + "    RETURN Twice(2)\r\n"
            + "FUNCTION H() AS VOID\r\n"
            + "    RETURN\r\n";

        /// <summary>ParseText with the flag: the tree says so and carries the parser's counters; without it, the tree does not skim.</summary>
        [Fact]
        public void Tree_SkimFlagAndCounters()
        {
            var text = SourceText.From(TwoFunctions);
            var skimming = XsSyntaxTree.ParseText(text, TestParser.VO, XsParseMode.Ide, "", skipBodies: true);
            Assert.True(skimming.SkipsBodies);
            Assert.Equal(2, skimming.SkippedBodies);
            Assert.Equal(1, skimming.FullBodies);
            Assert.Equal(TwoFunctions, skimming.Root.ToFullString());
            Assert.Equal(2, skimming.Root.DescendantNodes().OfType<UnparsedStatementsSyntax>().Count());

            foreach (var plain in new[]
            {
                XsSyntaxTree.ParseText(text, TestParser.VO),
                XsSyntaxTree.ParseText(text, TestParser.VO, XsParseMode.Ide, ""),
                XsSyntaxTree.ParseText(text, TestParser.VO, XsParseMode.Ide, "", skipBodies: false),
            })
            {
                Assert.False(plain.SkipsBodies);
                Assert.Equal(0, plain.SkippedBodies);
                Assert.Equal(0, plain.FullBodies);
                Assert.Empty(plain.Root.DescendantNodes().OfType<UnparsedStatementsSyntax>());
            }

            // Compiler mode ignores the flag: the tree does not skim (and so reparses incrementally as before)
            var compiler = XsSyntaxTree.ParseText(text, TestParser.VO, XsParseMode.Compiler, "", skipBodies: true);
            Assert.False(compiler.SkipsBodies);
            Assert.Equal(0, compiler.SkippedBodies);
            Assert.Empty(compiler.Root.DescendantNodes().OfType<UnparsedStatementsSyntax>());
        }

        /// <summary>
        /// A tree that skims never reuses green nodes of the old tree (unparsed nodes are not an incremental parser's input): an edit
        /// inside a body is a full parse that skims again, the new tree keeps the flag and has the counters of its own parse.
        /// </summary>
        [Fact]
        public void Tree_IncrementalOnSkimmingTreeParsesFully()
        {
            var t0 = XsSyntaxTree.ParseText(SourceText.From(TwoFunctions), TestParser.VO, XsParseMode.Ide, "", skipBodies: true);
            int at = TwoFunctions.IndexOf("? 1", System.StringComparison.Ordinal);
            var newText = t0.Text.WithChanges(new TextChange(new TextSpan(at, 0), "x := 5\r\n    "));
            var t1 = t0.ParseIncremental(newText);
            Assert.False(t1.LastParseWasIncremental);
            Assert.Equal(G.XsReparseOutcome.FullParse, t1.LastReparseOutcome);
            Assert.True(t1.SkipsBodies);
            Assert.Equal(2, t1.SkippedBodies);
            Assert.Equal(1, t1.FullBodies);
            Assert.Equal(newText.ToString(), t1.Root.ToFullString());
            Assert.Contains("x := 5", t1.Root.DescendantNodes().OfType<UnparsedStatementsSyntax>().First().ToFullString());

            // the same tree as a fresh skimming parse of the new text; WithChangedText is the same path
            var fresh = XsSyntaxTree.ParseText(newText, TestParser.VO, XsParseMode.Ide, "", skipBodies: true);
            Assert.True(t1.Root.IsEquivalentTo(fresh.Root));
            var t2 = (XsSyntaxTree)t1.WithChangedText(newText.WithChanges(new TextChange(new TextSpan(0, 0), "// c\r\n")));
            Assert.False(t2.LastParseWasIncremental);
            Assert.True(t2.SkipsBodies);
            Assert.Equal(2, t2.SkippedBodies);

            // a tree that does not skim still reparses incrementally, and stays non-skimming
            var p0 = XsSyntaxTree.ParseText(SourceText.From(TwoFunctions), TestParser.VO);
            var p1 = p0.ParseIncremental(p0.Text.WithChanges(new TextChange(new TextSpan(at, 0), "x := 5\r\n    ")));
            Assert.True(p1.LastParseWasIncremental);
            Assert.False(p1.SkipsBodies);
        }
    }
}
