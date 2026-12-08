//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>The dialect a corpus file is parsed with on all three sides of the runner.</summary>
    public sealed class CorpusFilesTests
    {
        [Theory]
        [InlineData("src/Runtime/XSharp.XPP.Tests/ClassCreateTests.prg", "XPP")]          // xsproj Dialect XPP
        [InlineData("src/CompilerTests/Applications/C667/Prg/C667.prg", "XPP")]           // viproj Dialect XBasePP
        [InlineData("src/CompilerTests/Applications/C583/Prg/C583.prg", "Harbour")]       // viproj Dialect Harbour
        [InlineData("src/Runtime/VOSDK/Applications/PaulStuff/Prg/ChildWinForm.prg", "VO")]
        public void DialectFor_XppAndHarbourProjects(string path, string expected)
        {
            Assert.Equal(expected, CorpusFiles.DialectFor(path));
        }

        /// <summary>The files of FoxPro projects are parsed as FoxPro.</summary>
        [Theory]
        [InlineData("src/Runtime/XSharp.VFP.Tests/CopyToTests.prg", "FoxPro")]            // xsproj Dialect FoxPro
        [InlineData("src/CompilerTests/Applications/R682/Prg/R682.prg", "FoxPro")]        // viproj Dialect FoxPro
        [InlineData("src/Runtime/XSharp.XPP.Tests/ClassCreateTests.prg", "XPP")]
        public void DialectFor_FoxProProjects(string path, string expected)
        {
            Assert.Equal(expected, CorpusFiles.DialectFor(path));
        }

        /// <summary>
        /// The parse option values of a FoxPro file, as its project sets them (MemVar, AllowDot, NoStandardDefs),
        /// in the form of XParseOptions.FromVsValues; no values for the files of the other dialects (their parse stays unchanged).
        /// </summary>
        [Theory]
        [InlineData("src/Runtime/XSharp.VFP.Tests/CopyToTests.prg", "dialect:FoxPro|memvar+|allowdot+|nostddefs-")]
        [InlineData("src/CompilerTests/Applications/R682/Prg/R682.prg", "dialect:FoxPro|memvar-|allowdot+|nostddefs-")]
        [InlineData("src/CompilerTests/Applications/C688/Prg/C688.prg", "dialect:FoxPro|memvar+|allowdot+|nostddefs-")]
        [InlineData("src/CompilerTests/Applications/R758/Prg/Start.prg", "dialect:FoxPro|memvar-|allowdot+|nostddefs+")]
        [InlineData("src/Runtime/XSharp.XPP.Tests/ClassCreateTests.prg", "")]
        [InlineData("src/Runtime/VOSDK/Applications/PaulStuff/Prg/ChildWinForm.prg", "")]
        [InlineData("src/Runtime/XSharp.Core/State/Set.prg", "")]
        public void OptionValuesFor_FoxProProjectOptions(string path, string expected)
        {
            Assert.Equal(expected, string.Join("|", CorpusFiles.OptionValuesFor(path)));
        }
    }
}
