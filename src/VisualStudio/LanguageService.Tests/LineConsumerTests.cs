//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.LanguageService.Colorizer;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// The token logic of the comment command, the identifier matching, the
    /// implement-interface light bulb and the debugger's proximity expressions (LineTokenConsumers) on the old source
    /// (characterization, expected values recorded from the first run and checked by hand) and on the new source (equal
    /// results).
    /// </summary>
    public class LineConsumerTests
    {
        private static string[] Values(string dialect) => new[] { "dialect:" + dialect };

        private static string Join(params string[] lines) => string.Join("\r\n", lines);

        // ---- MultiLineCommentStart_FromInnerLine ----

        private static readonly string[] CommentLines =
        {
            "FUNCTION F() AS VOID",         // 0
            "    x := 1 /* first",          // 1
            "    second",                   // 2
            "    third */",                 // 3
            "    RETURN",                   // 4
        };

        private static void AssertMultiLineCommentStart(IXsTokenSource source)
        {
            // the block comment's lines by the line flags of the source (the document's line state in VS)
            Func<int, bool> inComment = l => ColorCore.FlagsOf(source, l).HasFlag(LineFlags.MultiLineComments);
            Assert.Equal("FTTTF", string.Concat(Enumerable.Range(0, source.LineCount).Select(l => inComment(l) ? 'T' : 'F')));
            // cursor on the third line of the comment: the ML_COMMENT that starts on line 1 (column 11 after the 22 characters
            // of line 0 with its line break)
            var token = LineTokenConsumers.MultiLineCommentStart(source, 3, inComment);
            Assert.NotNull(token);
            Assert.Equal(XSharpLexer.ML_COMMENT, token.Type);
            Assert.Equal(33, token.StartIndex);
            Assert.Equal("/* first\r\n    second\r\n    third */", token.Text);
            // the same from the second line
            Assert.Equal(token.StartIndex, LineTokenConsumers.MultiLineCommentStart(source, 2, inComment).StartIndex);
            // a line without the flag: null, the tokens are not read
            Assert.Null(LineTokenConsumers.MultiLineCommentStart(source, 4, inComment));
            Assert.Null(LineTokenConsumers.MultiLineCommentStart(source, 0, inComment));
            // the flag without a comment on the line or above (a stale line state): walks to line 0 and gives null
            Assert.Null(LineTokenConsumers.MultiLineCommentStart(source, 0, l => true));
        }

        [Fact]
        public void MultiLineCommentStart_FromInnerLine()
        {
            AssertMultiLineCommentStart(SeamFixtures.Old(Join(CommentLines), Values("VO")));
        }

        // ---- IdentifierAt_PositionRules ----

        private static readonly string[] IdentifierLines =
        {
            "FUNCTION F() AS VOID",         // 0
            "    abc := def + 1",           // 1
            "    RETURN",                   // 2
        };

        private static string IdentifierAt(IXsTokenSource source, int line, int column)
        {
            var token = LineTokenConsumers.IdentifierAt(source.LineTokens(line, true), source.LineStart(line) + column);
            return token == null ? "null" : token.Text + "@" + (token.StartIndex - source.LineStart(line));
        }

        private static void AssertIdentifierAt(IXsTokenSource source)
        {
            // "abc" at columns 4..6: start, middle, last character; one past the end (the blank) is not in it
            Assert.Equal("abc@4", IdentifierAt(source, 1, 4));
            Assert.Equal("abc@4", IdentifierAt(source, 1, 5));
            Assert.Equal("abc@4", IdentifierAt(source, 1, 6));
            Assert.Equal("null", IdentifierAt(source, 1, 7));
            // "def" at 11..13; one past its end
            Assert.Equal("def@11", IdentifierAt(source, 1, 11));
            Assert.Equal("null", IdentifierAt(source, 1, 14));
            // the operator and the literal are no identifiers
            Assert.Equal("null", IdentifierAt(source, 1, 8));
            Assert.Equal("null", IdentifierAt(source, 1, 17));
            // a keyword at the position
            Assert.Equal("null", IdentifierAt(source, 2, 4));
            Assert.Equal("null", IdentifierAt(source, 0, 0));
            // the rule itself: start and stop inclusive
            var abc = LineTokenConsumers.IdentifierAt(source.LineTokens(1, true), source.LineStart(1) + 4);
            Assert.True(LineTokenConsumers.MatchesPosition(abc, abc.StartIndex));
            Assert.True(LineTokenConsumers.MatchesPosition(abc, abc.StopIndex));
            Assert.False(LineTokenConsumers.MatchesPosition(abc, abc.StartIndex - 1));
            Assert.False(LineTokenConsumers.MatchesPosition(abc, abc.StopIndex + 1));
        }

        [Fact]
        public void IdentifierAt_PositionRules()
        {
            AssertIdentifierAt(SeamFixtures.Old(Join(IdentifierLines), Values("VO")));
        }

        // ---- EntityImplements_ContinuedHeader ----

        private static readonly string[] ImplementsLines =
        {
            "CLASS Foo ;",                  // 0
            "  IMPLEMENTS IBar",            // 1
            "END CLASS",                    // 2
            "CLASS Baz ;",                  // 3
            "  INHERIT Qux",                // 4
            "END CLASS",                    // 5
            "CLASS One IMPLEMENTS IBar",    // 6
            "END CLASS",                    // 7
            "",                             // 8
            "  IMPLEMENTS IBar",            // 9
        };

        private static void AssertEntityImplements(IXsTokenSource source)
        {
            Func<int, LineFlags> flagsOf = l => ColorCore.FlagsOf(source, l);
            Assert.Equal("-C--C-----", string.Concat(Enumerable.Range(0, source.LineCount).Select(l => flagsOf(l).HasFlag(LineFlags.IsContinued) ? 'C' : '-')));
            // IMPLEMENTS on the continued line of the header
            Assert.True(LineTokenConsumers.EntityImplements(source, 0, flagsOf));
            // a continued header without
            Assert.False(LineTokenConsumers.EntityImplements(source, 3, flagsOf));
            // on the entity line itself
            Assert.True(LineTokenConsumers.EntityImplements(source, 6, flagsOf));
            // a line without tokens: false, the following lines are not read
            Assert.False(LineTokenConsumers.EntityImplements(source, 8, l => l == 9 ? LineFlags.IsContinued : LineFlags.None));
            // the continuation comes from the flags only: line 9 joined by flags gives true from line 7
            Assert.False(LineTokenConsumers.EntityImplements(source, 7, flagsOf));
            Assert.True(LineTokenConsumers.EntityImplements(source, 7, l => l == 8 || l == 9 ? LineFlags.IsContinued : LineFlags.None));
        }

        [Fact]
        public void EntityImplements_ContinuedHeader()
        {
            AssertEntityImplements(SeamFixtures.Old(Join(ImplementsLines), Values("VO")));
        }

        // ---- ProximityExpressions_ChainsAndLiterals ----

        private static readonly string[] ProximityLines =
        {
            "FUNCTION F() AS VOID",                 // 0
            "    oObj:Prop := SELF:x + 1 // c",     // 1
            "    y := \"s\"",                       // 2
            "    oA:/* c */B := SUPER:z",           // 3
            "    n := 1 + ;",                       // 4
            "        2",                            // 5
            "    RETURN",                           // 6
        };

        private static readonly Dictionary<string, string> Locals = new Dictionary<string, string>(StringComparer.OrdinalIgnoreCase)
        {
            { "oobj", "oObjDeclared" },
        };

        private static string LocalName(string name) => Locals.TryGetValue(name, out var declared) ? declared : name;

        private static string Proximity(IXsTokenSource source, int firstLine, int lineCount, Func<string, string> localName)
        {
            var list = new List<string>();
            LineTokenConsumers.AddProximityExpressions(source, firstLine, lineCount, localName, list);
            return string.Join(" | ", list);
        }

        private static void AssertProximityExpressions(IXsTokenSource source)
        {
            Func<string, string> same = n => n;
            // chains, literals; the blanks and the comment end a chain
            Assert.Equal("oObj | oObj:Prop | SELF:x | 1 | y | \"s\"", Proximity(source, 1, 2, same));
            // the declared name of a local for the first identifier of a chain
            Assert.Equal("oObjDeclared | oObjDeclared:Prop | SELF:x | 1", Proximity(source, 1, 1, LocalName));
            // a block comment ends the chain
            Assert.Equal("oA | B | SUPER:z", Proximity(source, 3, 1, same));
            // each line with its continued lines: the continued line is read twice (the literal 2 twice, an identifier once)
            Assert.Equal("n | 1 | 2 | 2", Proximity(source, 4, 2, same));
            // no lines
            Assert.Equal("", Proximity(source, 1, 0, same));
            // a line out of range: throws before anything is added
            var list = new List<string> { "SELF" };
            Assert.Throws<ArgumentOutOfRangeException>(() => LineTokenConsumers.AddProximityExpressions(source, 5, 3, same, list));
            Assert.Throws<ArgumentOutOfRangeException>(() => LineTokenConsumers.AddProximityExpressions(source, -1, 2, same, list));
            Assert.Equal(new[] { "SELF" }, list);
        }

        [Fact]
        public void ProximityExpressions_ChainsAndLiterals()
        {
            AssertProximityExpressions(SeamFixtures.Old(Join(ProximityLines), Values("VO")));
        }

        // ---- Group1b_TreeEqualsLexer ----

        [Fact]
        public void Group1b_TreeEqualsLexer()
        {
            AssertMultiLineCommentStart(SeamFixtures.New(Join(CommentLines), "VO", Values("VO")));
            AssertIdentifierAt(SeamFixtures.New(Join(IdentifierLines), "VO", Values("VO")));
            AssertEntityImplements(SeamFixtures.New(Join(ImplementsLines), "VO", Values("VO")));
            AssertProximityExpressions(SeamFixtures.New(Join(ProximityLines), "VO", Values("VO")));
            // the lines the four consumers read are the same tokens on both sources; the Column differences are the known ones of
            // the old lexer, listed literally (line, token index in LineTokens(line, true), text, old / tree Column)
            // the line break after the block comment that ends on line 3 (tree: column 12 of "    third */")
            Assert.Equal("3:0:\\r\\n:34/12", ColumnDifferences(CommentLines));
            Assert.Equal("", ColumnDifferences(IdentifierLines));
            // the line break after a ';' continuation (tree: the column after the ';')
            Assert.Equal("0:5:\\r\\n:10/11 3:5:\\r\\n:10/11", ColumnDifferences(ImplementsLines));
            Assert.Equal("4:10:\\r\\n:13/14", ColumnDifferences(ProximityLines));
        }

        /// <summary>
        /// Compares LineTokens(line, true) of every line of the two sources (all members but Column), checks that the tree's
        /// Column is the token's position in its line, and returns the tokens whose old Column differs.
        /// </summary>
        private static string ColumnDifferences(string[] lines)
        {
            var text = Join(lines);
            var old = SeamFixtures.Old(text, Values("VO"));
            var tree = SeamFixtures.New(text, "VO", Values("VO"));
            Assert.Equal(old.LineCount, tree.LineCount);
            var differences = new List<string>();
            for (int line = 0; line < old.LineCount; line++)
            {
                var o = old.LineTokens(line, true);
                var t = tree.LineTokens(line, true);
                SeamFixtures.AssertSameTokens(o, t, "line " + line, compareColumn: false);
                for (int i = 0; i < o.Count; i++)
                {
                    Assert.Equal(t[i].StartIndex - tree.LineStart(tree.LineOf(t[i].StartIndex)), t[i].Column);
                    if (o[i].Column != t[i].Column)
                        differences.Add(line + ":" + i + ":" + SeamFixtures.Show(o[i]).Split('|')[0].TrimStart('[') + ":" + o[i].Column + "/" + t[i].Column);
                }
            }
            return string.Join(" ", differences);
        }
    }
}
