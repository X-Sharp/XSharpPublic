//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;
using System.Reflection;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.LanguageService.Colorizer;
using XSharp.Settings;
using XSharpModel;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>The tests that set XEditorSettings.KeywordCase (a static) run alone.</summary>
    [CollectionDefinition("KeywordCaseStatic", DisableParallelization = true)]
    public class KeywordCaseStaticCollection { }

    /// <summary>
    /// The tokenizer's token logic (TokenListCore: GetTokenList,
    /// GetTokensUnderCursor, GetTokenListBeforeCaret, which completion, signature help, quick info, peek and goto use) on the
    /// old source (characterization, expected values recorded from the first run and checked by hand) and on the new source
    /// (equal results). The expected lists are "Text/Type@offset in the line" of the tokens handed out.
    /// </summary>
    [Collection("KeywordCaseStatic")]
    public class TokenListTests
    {
        private static string[] Values(string dialect) => new[] { "dialect:" + dialect };

        private static string Join(params string[] lines) => string.Join("\r\n", lines);

        private static readonly Dictionary<int, string> TypeNames = BuildTypeNames();

        private static Dictionary<int, string> BuildTypeNames()
        {
            var names = new Dictionary<int, string>();
            foreach (var field in typeof(XSharpLexer).GetFields(BindingFlags.Public | BindingFlags.Static))
            {
                if (field.IsLiteral && field.FieldType == typeof(int) && !field.Name.StartsWith("FIRST_") && !field.Name.StartsWith("LAST_"))
                {
                    var value = (int)field.GetRawConstantValue();
                    if (!names.ContainsKey(value))
                        names.Add(value, field.Name);
                }
            }
            return names;
        }

        private static string TypeName(int type) => TypeNames.TryGetValue(type, out var name) ? name : type.ToString();

        /// <summary>The tokens as "Text/Type@column" (the column from the token's start and its line's start in the source).</summary>
        private static string Show(IXsTokenSource s, IList<IToken> tokens)
            => string.Join(" ", tokens.Select(t => (t.Text ?? "").Replace("\r", "\\r").Replace("\n", "\\n") + "/" + TypeName(t.Type) + "@" + (t.StartIndex - s.LineStart(s.LineOf(t.StartIndex)))));

        private static string Result(IXsTokenSource s, IList<IToken> tokens, CompletionState state)
            => "[" + state + "] " + Show(s, tokens);

        private static int EndOf(IXsTokenSource s, string[] lines, int line) => s.LineStart(line) + lines[line].Length;

        // ---- GetTokenList_MemberChain ----

        private static readonly string[] MemberChainLines =
        {
            "FUNCTION F() AS VOID",         // 0
            "    oObj:Method(1):Prop",      // 1
            "    RETURN",                   // 2
        };

        private static void AssertMemberChain(IXsTokenSource s)
        {
            // caret at the end of line 1: the arguments between the parens are dropped (the closing paren is before the caret)
            var tokens = TokenListCore.GetTokenList(s, 1, EndOf(s, MemberChainLines, 1), false, out var state);
            Assert.Equal("[InstanceMembers] oObj/ID@4 :/COLON@8 Method/ID@9 (/LPAREN@15 )/RPAREN@17 :/COLON@18 Prop/ID@19",
                Result(s, tokens, state));
        }

        [Fact]
        public void GetTokenList_MemberChain()
        {
            AssertMemberChain(SeamFixtures.Old(Join(MemberChainLines), Values("VO")));
        }

        // ---- GetTokenList_ContinuedStatement ----

        private static readonly string[] ContinuedLines =
        {
            "FUNCTION F() AS VOID",         // 0
            "    x := Foo( ;",              // 1
            "      a, b)",                  // 2
            "    RETURN",                   // 3
        };

        private static void AssertContinued(IXsTokenSource s)
        {
            // caret on line 2 after "a," (column 8); the caller has adjusted the line to the statement's first line 1
            var tokens = TokenListCore.GetTokenList(s, 1, s.LineStart(2) + 8, false, out var state);
            // the continued line's tokens follow; the ending comma is dropped, "b" is after the caret
            Assert.Equal("[General] x/ID@4 :=/ASSIGN_OP@6 Foo/ID@9 (/LPAREN@12 a/ID@6", Result(s, tokens, state));
        }

        [Fact]
        public void GetTokenList_ContinuedStatement()
        {
            AssertContinued(SeamFixtures.Old(Join(ContinuedLines), Values("VO")));
        }

        // ---- BeforeCaret_InsideCall ----

        private static readonly string[] InsideCallLines =
        {
            "FUNCTION F() AS VOID",         // 0
            "    Foo(1, Bar(2, ",           // 1
            "    RETURN",                   // 2
        };

        private static void AssertBeforeCaret(IXsTokenSource s)
        {
            // the signature help shape: caret at the end of line 1, inside the open call of Bar
            var tokens = TokenListCore.GetTokenListBeforeCaret(s, 1, EndOf(s, InsideCallLines, 1), false, out var state);
            // the ending comma is dropped, the state after a comma is General
            Assert.Equal("[General] Foo/ID@4 (/LPAREN@7 1/INT_CONST@8 ,/COMMA@9 Bar/ID@11 (/LPAREN@14 2/INT_CONST@15",
                Result(s, tokens, state));
            // the caret after "Foo(" (column 8, on the "1"): the comma after it ends the list
            tokens = TokenListCore.GetTokenListBeforeCaret(s, 1, s.LineStart(1) + 8, false, out state);
            Assert.Equal("[Members] Foo/ID@4 (/LPAREN@7 1/INT_CONST@8", Result(s, tokens, state));
        }

        [Fact]
        public void BeforeCaret_InsideCall()
        {
            AssertBeforeCaret(SeamFixtures.Old(Join(InsideCallLines), Values("VO")));
        }

        // ---- UnderCursor_IdentifierAndUdcKeyword ----

        private static readonly string[] UnderCursorLines =
        {
            "FUNCTION F(x) AS VOID",        // 0
            "    y := Left(abc, 2)",        // 1
            "    DEFAULT x TO 1",           // 2 (VO: a UDC)
            "    o:Foo(1):Bar := 2",        // 3
            "    RETURN",                   // 4
        };

        private static void AssertUnderCursor(IXsTokenSource s)
        {
            // cursor in the middle of "abc" (column 15): what is left of the open paren goes
            var tokens = TokenListCore.GetTokensUnderCursor(s, 1, s.LineStart(1) + 15, false, out var state);
            Assert.Equal("[Members] abc/ID@14", Result(s, tokens, state));
            // cursor on "DEFAULT" (column 5): the UDC keyword alone, as UDC_KEYWORD
            tokens = TokenListCore.GetTokensUnderCursor(s, 2, s.LineStart(2) + 5, false, out state);
            Assert.Equal("[General] DEFAULT/UDC_KEYWORD@4", Result(s, tokens, state));
            // cursor in the middle of "Bar" (column 14): the chain with the arguments dropped
            tokens = TokenListCore.GetTokensUnderCursor(s, 3, s.LineStart(3) + 14, false, out state);
            Assert.Equal("[InstanceMembers] o/ID@4 :/COLON@5 Foo/ID@6 (/LPAREN@9 )/RPAREN@11 :/COLON@12 Bar/ID@13", Result(s, tokens, state));
            // cursor on ":=" (column 17): an operator under the cursor ends the walk, it stays in the list
            tokens = TokenListCore.GetTokensUnderCursor(s, 3, s.LineStart(3) + 17, false, out state);
            Assert.Equal("[General] o/ID@4 :/COLON@5 Foo/ID@6 (/LPAREN@9 )/RPAREN@11 :/COLON@12 Bar/ID@13 :=/ASSIGN_OP@17",
                Result(s, tokens, state));
        }

        [Fact]
        public void UnderCursor_IdentifierAndUdcKeyword()
        {
            AssertUnderCursor(SeamFixtures.Old(Join(UnderCursorLines), Values("VO")));
        }

        // ---- GetTokenList_ValueBecomesId ----

        private static readonly string[] ValueLines =
        {
            "CLASS Foo",                                                    // 0
            "    PROPERTY Name AS STRING GET _name SET _name := VALUE",     // 1
            "END CLASS",                                                    // 2
        };

        private static void AssertValueBecomesId(IXsTokenSource s)
        {
            var tokens = TokenListCore.GetTokenList(s, 1, EndOf(s, ValueLines, 1), false, out var state);
            // AS clears the list; the keywords are left out (no includeKeywords); VALUE is handed out as ID
            Assert.Equal("[General] STRING/STRING@21 _name/ID@32 _name/ID@42 :=/ASSIGN_OP@48 VALUE/ID@51", Result(s, tokens, state));
        }

        [Fact]
        public void GetTokenList_ValueBecomesId()
        {
            AssertValueBecomesId(SeamFixtures.Old(Join(ValueLines), Values("VO")));
        }

        // ---- TokenizerMutation_TreeFresh_LexerShared ----

        private static readonly string[] MutationLines =
        {
            "CLASS Foo",                                                    // 0
            "    PROPERTY Name AS STRING GET _name SET _name := VALUE",     // 1
            "END CLASS",                                                    // 2
            "FUNCTION F() AS INT",                                          // 3
            "    return x",                                                 // 4
        };

        /// <summary>Runs the two mutating calls (VALUE becomes ID; with keywords the keyword text formatted upper case) and
        /// returns LineTokens of the two lines afterwards.</summary>
        private static string MutateAndReread(IXsTokenSource s)
        {
            var saved = XEditorSettings.KeywordCase;
            try
            {
                XEditorSettings.KeywordCase = KeywordCase.Upper;
                TokenListCore.GetTokenList(s, 1, EndOf(s, MutationLines, 1), false, out _);
                var tokens = TokenListCore.GetTokenList(s, 4, EndOf(s, MutationLines, 4), false, out var state, includeKeywords: true);
                // the call itself hands out the mutated tokens on both sources
                Assert.Equal("[General] RETURN/RETURN@4 x/ID@11", Result(s, tokens, state));
            }
            finally
            {
                XEditorSettings.KeywordCase = saved;
            }
            return Show(s, s.LineTokens(1, false).Where(t => t.Channel == XSharpLexer.DefaultTokenChannel).ToList()) + " | "
                + Show(s, s.LineTokens(4, false).Where(t => t.Channel == XSharpLexer.DefaultTokenChannel).ToList());
        }

        [Fact]
        public void TokenizerMutation_TreeFresh_LexerShared()
        {
            // old path: the document's shared token objects keep the mutations (as today)
            var old = SeamFixtures.Old(Join(MutationLines), Values("VO"));
            Assert.Equal("PROPERTY/PROPERTY@4 Name/ID@13 AS/AS@18 STRING/STRING@21 GET/GET@28 _name/ID@32 SET/SET@38 _name/ID@42"
                + " :=/ASSIGN_OP@48 VALUE/ID@51 \\r\\n/EOS@56 | RETURN/RETURN@4 x/ID@11 /EOS@12 /EOF@12", MutateAndReread(old));
            // new path: the source hands out fresh copies per call; the next LineTokens shows the unmutated values
            var tree = SeamFixtures.New(Join(MutationLines), "VO", Values("VO"));
            Assert.True(tree.CopiesTokens);
            Assert.Equal("PROPERTY/PROPERTY@4 Name/ID@13 AS/AS@18 STRING/STRING@21 GET/GET@28 _name/ID@32 SET/SET@38 _name/ID@42"
                + " :=/ASSIGN_OP@48 VALUE/VALUE@51 \\r\\n/EOS@56 | return/RETURN@4 x/ID@11 /EOS@12 /EOF@12", MutateAndReread(tree));
        }

        // ---- Group2a_TreeEqualsLexer ----

        [Fact]
        public void Group2a_TreeEqualsLexer()
        {
            AssertMemberChain(SeamFixtures.New(Join(MemberChainLines), "VO", Values("VO")));
            AssertContinued(SeamFixtures.New(Join(ContinuedLines), "VO", Values("VO")));
            AssertBeforeCaret(SeamFixtures.New(Join(InsideCallLines), "VO", Values("VO")));
            AssertUnderCursor(SeamFixtures.New(Join(UnderCursorLines), "VO", Values("VO")));
            AssertValueBecomesId(SeamFixtures.New(Join(ValueLines), "VO", Values("VO")));
        }
    }
}
