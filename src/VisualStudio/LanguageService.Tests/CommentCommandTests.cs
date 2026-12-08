//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using XSharp.LanguageService.Commands;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// Uncomment (and Toggle Block Comment) on a line that holds a /* */ pair of its own removes that pair, also when the
    /// line lies inside a multi-line block comment, whose opening /* the command used to strip instead (leaving "/*text").
    /// </summary>
    public class CommentCommandTests
    {
        [Theory]
        // line text, column of the selection start, expected (open, close) or (-1, -1)
        [InlineData("   /*text*/", 3, 3, 9)]          // the selection starts at the /* (what Comment selected)
        [InlineData("   /*text*/", 6, 3, 9)]          // the caret inside the pair
        [InlineData("   /*text*/", 11, 3, 9)]         // the caret behind the */
        [InlineData("x := 1 /* note */ + 2", 2, -1, -1)] // the caret in front of the pair
        [InlineData("   plain text", 5, -1, -1)]      // no pair on the line
        [InlineData("   /* open only", 5, -1, -1)]    // a block comment that goes on below
        [InlineData("a */ b /*c*/", 9, 7, 10)]        // the end of a block from above, then a pair of its own
        public void InlineBlockComment_FindsThePairAroundTheColumn(string line, int column, int open, int close)
        {
            var found = CommentCommand.InlineBlockComment(line, column);

            Assert.Equal((open, close), found ?? (-1, -1));
        }
    }
}
