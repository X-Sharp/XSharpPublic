using System;
using System.IO;
using XSharp.Syntax.Diff;
using Xunit;

namespace XSharp.Syntax.Tests
{
    public class OracleAllowlistTests
    {
        private static OracleAllowlist Load(string json)
        {
            var p = Path.Combine(Path.GetTempPath(), "oracle-allowlist-" + Guid.NewGuid().ToString("N") + ".json");
            File.WriteAllText(p, json);
            try { return OracleAllowlist.Load(p); }
            finally { File.Delete(p); }
        }

        [Fact]
        public void Match_GlobAndVerdicts()
        {
            var al = Load("[ { \"files\": \"corpus/**/*.prg\", \"antlr\": \"ok\", \"new\": \"error\", \"reason\": \"r\" } ]");
            Assert.Equal(0, al.Match("corpus/x/a.prg", "ok", "error"));
            Assert.Null(al.Match("corpus/x/a.prg", "error", "ok"));    // other direction
            Assert.Null(al.Match("other/a.prg", "ok", "error"));       // other file
        }

        /// <summary>
        /// An entry may name the new parser's first diagnostic (<c>newFirstDiagnostic</c>, exact text); it then matches only a
        /// disagreement with that diagnostic, so it allowlists that one fact of the file and not any later new-parser error there.
        /// </summary>
        [Fact]
        public void Match_NewFirstDiagnostic_NarrowsTheEntry()
        {
            var al = Load("[ { \"files\": \"corpus/a.prg\", \"antlr\": \"ok\", \"new\": \"error\", \"newFirstDiagnostic\": \"XS9002 x\", \"reason\": \"r\" } ]");
            Assert.Equal(0, al.Match("corpus/a.prg", "ok", "error", "XS9002 x"));
            Assert.Null(al.Match("corpus/a.prg", "ok", "error", "XS1003 y"));  // another first error
            Assert.Null(al.Match("corpus/a.prg", "ok", "error", null));
            Assert.Null(al.Match("corpus/a.prg", "ok", "error"));
            // without the field an entry matches whatever the diagnostic is (unchanged)
            var plain = Load("[ { \"files\": \"corpus/a.prg\", \"antlr\": \"ok\", \"new\": \"error\", \"reason\": \"r\" } ]");
            Assert.Equal(0, plain.Match("corpus/a.prg", "ok", "error", "XS1003 y"));
            Assert.Throws<AllowlistException>(() => Load("[ { \"files\": \"a.prg\", \"antlr\": \"ok\", \"new\": \"error\", \"newFirstDiagnostic\": \" \", \"reason\": \"r\" } ]"));
        }

        [Fact]
        public void Match_FirstMatchWins()
        {
            var al = Load("[ { \"files\": \"other/**\", \"antlr\": \"ok\", \"new\": \"error\", \"reason\": \"r0\" }, " +
                          "{ \"files\": \"**\", \"antlr\": \"ok\", \"new\": \"error\", \"reason\": \"r1\" }, " +
                          "{ \"files\": \"**/a.prg\", \"antlr\": \"ok\", \"new\": \"error\", \"reason\": \"r2\" } ]");
            Assert.Equal(1, al.Match("x/a.prg", "ok", "error"));
            Assert.Equal(0, al.Match("other/a.prg", "ok", "error"));
        }

        [Fact]
        public void UnusedEntries_ListsEntriesWithoutMatch()
        {
            var al = Load("[ { \"files\": \"a/**\", \"antlr\": \"ok\", \"new\": \"error\", \"reason\": \"r\" }, " +
                          "{ \"files\": \"b/**\", \"antlr\": \"error\", \"new\": \"ok\", \"reason\": \"r\" }, " +
                          "{ \"files\": \"c/**\", \"antlr\": \"ok\", \"new\": \"error\", \"reason\": \"r\" } ]");
            Assert.Equal(new[] { 0, 1, 2 }, al.UnusedEntries());
            Assert.Equal(1, al.Match("b/x.prg", "error", "ok"));
            Assert.Equal(new[] { 0, 2 }, al.UnusedEntries());
        }

        [Fact]
        public void Load_EmptyArray_MatchesNothing()
        {
            var al = Load("[]");
            Assert.Null(al.Match("a.prg", "ok", "error"));
            Assert.Empty(al.UnusedEntries());
        }

        [Theory]
        [InlineData("[ { \"files\": \"**\", \"antlr\": \"ok\", \"new\": \"error\" } ]", "reason")]
        [InlineData("[ { \"files\": \"**\", \"antlr\": \"ok\", \"new\": \"error\", \"reason\": \"  \" } ]", "reason")]
        [InlineData("[ { \"files\": \"**\", \"antlr\": \"ok\", \"new\": \"ok\", \"reason\": \"r\" } ]", "differ")]
        [InlineData("[ { \"files\": \"**\", \"antlr\": \"ok\", \"new\": \"maybe\", \"reason\": \"r\" } ]", "maybe")]
        [InlineData("[ { \"files\": \"**\", \"antlr\": \"fine\", \"new\": \"error\", \"reason\": \"r\" } ]", "fine")]
        [InlineData("[ { \"files\": \"**\", \"new\": \"error\", \"reason\": \"r\" } ]", "antlr")]
        [InlineData("[ { \"files\": \"**\", \"antlr\": \"ok\", \"reason\": \"r\" } ]", "new")]
        [InlineData("[ { \"antlr\": \"ok\", \"new\": \"error\", \"reason\": \"r\" } ]", "files")]
        [InlineData("{ }", "array")]
        [InlineData("[ 1 ]", "object")]
        public void Load_Invalid_ThrowsSetupError(string json, string what)
        {
            var ex = Assert.ThrowsAny<Exception>(() => Load(json));
            Assert.True(DiffRun.IsSetupError(ex));
            Assert.Contains(what, ex.Message);
        }

        [Fact]
        public void Load_NotJson_ThrowsSetupError()
        {
            var ex = Assert.ThrowsAny<Exception>(() => Load("[ {"));
            Assert.True(DiffRun.IsSetupError(ex));
        }
    }
}
