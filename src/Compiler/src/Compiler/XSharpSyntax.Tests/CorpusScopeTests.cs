//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.IO;
using System.Linq;
using XSharp.Syntax.Diff;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>The project dialect of a corpus file and the scope classes of the runner.</summary>
    public sealed class CorpusScopeTests
    {
        private static CorpusScope Load(string json)
        {
            var p = Path.Combine(Path.GetTempPath(), "corpus-scope-" + Guid.NewGuid().ToString("N") + ".json");
            File.WriteAllText(p, json);
            try { return CorpusScope.Load(p); }
            finally { File.Delete(p); }
        }

        [Fact]
        public void ProjectDialect_FromViprojAndXsproj()
        {
            // CompilerTests applications: the Dialect of the viproj entry, whatever it is (DialectFor maps it to Core, VO, XPP, Harbour or FoxPro)
            Assert.Equal("XBasePP", CorpusFiles.ProjectDialectFor("src/CompilerTests/Applications/C667/Prg/C667.prg"));
            Assert.Equal("VO", CorpusFiles.ProjectDialectFor("src/CompilerTests/Applications/R768/Prg/R768.prg"));
            Assert.Equal("Vulcan", CorpusFiles.ProjectDialectFor("src/CompilerTests/Applications/C461/Prg/C461.prg"));
            // runtime files: the Dialect of the project that lists them
            Assert.Equal("FoxPro", CorpusFiles.ProjectDialectFor("src/Runtime/XSharp.VFP.Tests/CopyToTests.prg"));
            Assert.Equal("XPP", CorpusFiles.ProjectDialectFor("src/Runtime/XSharp.XPP.Tests/ClassCreateTests.prg"));
            Assert.Equal("Harbour", CorpusFiles.ProjectDialectFor("src/Runtime/XSharp.Harbour.Tests/GeneralTests.prg"));
            Assert.Equal("XBaseNet", CorpusFiles.ProjectDialectFor("src/Runtime/XSharp.VFP.UI/Form.prg"));
            Assert.Equal("Core", CorpusFiles.ProjectDialectFor("src/Runtime/XSharp.Core/State/Set.prg"));
            // a file in no project: the FoxPro script lies in the folder of XSharp.VFP.UI, which does not list it
            Assert.Null(CorpusFiles.ProjectDialectFor("src/Runtime/XSharp.VFP.UI/FoxProClassMembers/dumpMembers.PRG"));
            // the parse dialect: XBasePP becomes XPP (CorpusFilesTests)
            Assert.Equal("XPP", CorpusFiles.DialectFor("src/CompilerTests/Applications/C667/Prg/C667.prg"));
            Assert.Equal("VO", CorpusFiles.DialectFor("src/CompilerTests/Applications/R768/Prg/R768.prg"));
        }

        [Fact]
        public void ProjectDialect_AbsolutePathAndBackslashes_SameAsRelative()
        {
            var relative = "src/Runtime/XSharp.VFP.Tests/CopyToTests.prg";
            Assert.Equal("FoxPro", CorpusFiles.ProjectDialectFor(Path.Combine(CorpusFiles.RepoRoot, relative.Replace('/', Path.DirectorySeparatorChar))));
            Assert.Equal("FoxPro", CorpusFiles.ProjectDialectFor(relative.Replace('/', '\\')));
        }

        [Fact]
        public void ProjectDialect_SdkStyleProjectOwnsTheFolderPrgFiles()
        {
            var root = Path.Combine(Path.GetTempPath(), "corpus-sdk-" + Guid.NewGuid().ToString("N"));
            try
            {
                string Write(string rel, string text)
                {
                    var p = Path.Combine(root, rel.Replace('/', Path.DirectorySeparatorChar));
                    Directory.CreateDirectory(Path.GetDirectoryName(p)!);
                    File.WriteAllText(p, text);
                    return p;
                }
                // SDK-style FoxPro project without <Compile Include>: default items, minus the Compile Remove globs
                Write("Fox/Fox.xsproj", "<Project Sdk=\"Microsoft.NET.Sdk\">\r\n  <PropertyGroup>\r\n    <Dialect>FoxPro</Dialect>\r\n" +
                    "  </PropertyGroup>\r\n  <ItemGroup>\r\n    <Compile Remove=\"Scripts\\**;Old.prg\" />\r\n  </ItemGroup>\r\n</Project>\r\n");
                var top = Write("Fox/Top.prg", "");
                var sub = Write("Fox/Sub/Deep.PRG", "");
                var removedGlob = Write("Fox/Scripts/Script.prg", "");
                var removedFile = Write("Fox/Old.prg", "");
                var bin = Write("Fox/obj/Debug/Gen.prg", "");
                // a nested project folder: its own project decides (the nearest project folder wins)
                Write("Fox/Nested/Nested.xsproj", "<Project Sdk=\"Microsoft.NET.Sdk\">\r\n  <PropertyGroup>\r\n    <Dialect>Core</Dialect>\r\n" +
                    "  </PropertyGroup>\r\n</Project>\r\n");
                var nested = Write("Fox/Nested/N.prg", "");
                // SDK-style with EnableDefaultCompileItems false: only explicit includes
                Write("NoDefaults/NoDefaults.xsproj", "<Project>\r\n  <Import Project=\"Sdk.props\" Sdk=\"Microsoft.NET.Sdk\" />\r\n" +
                    "  <PropertyGroup>\r\n    <Dialect>Harbour</Dialect>\r\n    <EnableDefaultCompileItems>false</EnableDefaultCompileItems>\r\n" +
                    "  </PropertyGroup>\r\n  <ItemGroup>\r\n    <Compile Include=\"Listed.prg\" />\r\n  </ItemGroup>\r\n</Project>\r\n");
                var listed = Write("NoDefaults/Listed.prg", "");
                var unlisted = Write("NoDefaults/Unlisted.prg", "");
                // an old-style project without Sdk: only explicit includes, as before
                Write("Old/Old.xsproj", "<Project ToolsVersion=\"4.0\">\r\n  <PropertyGroup>\r\n    <Dialect>XPP</Dialect>\r\n" +
                    "  </PropertyGroup>\r\n  <ItemGroup>\r\n    <Compile Include=\"A.prg\" />\r\n  </ItemGroup>\r\n</Project>\r\n");
                var oldListed = Write("Old/A.prg", "");
                var oldUnlisted = Write("Old/B.prg", "");

                Assert.Equal("FoxPro", CorpusFiles.ProjectDialectUnder(top, root));
                Assert.Equal("FoxPro", CorpusFiles.ProjectDialectUnder(sub, root));
                Assert.Null(CorpusFiles.ProjectDialectUnder(removedGlob, root));
                Assert.Null(CorpusFiles.ProjectDialectUnder(removedFile, root));
                Assert.Null(CorpusFiles.ProjectDialectUnder(bin, root));
                Assert.Equal("Core", CorpusFiles.ProjectDialectUnder(nested, root));
                Assert.Equal("Harbour", CorpusFiles.ProjectDialectUnder(listed, root));
                Assert.Null(CorpusFiles.ProjectDialectUnder(unlisted, root));
                Assert.Equal("XPP", CorpusFiles.ProjectDialectUnder(oldListed, root));
                Assert.Null(CorpusFiles.ProjectDialectUnder(oldUnlisted, root));
            }
            finally
            {
                try { Directory.Delete(root, true); } catch (IOException) { }
            }
        }

        [Fact]
        public void Classify_ForeignAndInvalid()
        {
            var scope = Load("[ { \"files\": \"src/x/bad.prg\", \"class\": \"invalid-code\", \"reason\": \"crash test\" } ]");

            // no project dialect is foreign: XBase++, Harbour and FoxPro are in scope
            foreach (var dialect in new[] { "Vulcan", "XBaseNet", "Core", "VO", "XBasePP", "XPP", "Harbour", "harbour", "FoxPro", "foxpro", null })
            {
                Assert.Equal(ScopeClass.InScope, scope.Classify("src/x/ok.prg", dialect).Class);
            }

            var invalid = scope.Classify("src/x/bad.prg", "Vulcan");
            Assert.Equal(ScopeClass.InvalidCode, invalid.Class);
            Assert.Equal("crash test", invalid.Reason);
        }

        [Fact]
        public void Classify_ListedPathWinsOverTheProjectDialect()
        {
            var scope = Load("[ { \"files\": \"src/x/**\", \"class\": \"foreign-dialect\", \"reason\": \"a script\" }," +
                             "  { \"files\": \"src/y/**\", \"class\": \"invalid-code\", \"reason\": \"broken\" } ]");

            Assert.Equal((ScopeClass.ForeignDialect, "a script"), scope.Classify("src/x/a.prg", null));
            Assert.Equal((ScopeClass.ForeignDialect, "a script"), scope.Classify("src/x/a.prg", "Core"));
            Assert.Equal((ScopeClass.InvalidCode, "broken"), scope.Classify("src/y/a.prg", "FoxPro"));
        }

        [Fact]
        public void Classify_ScopeFileOfTheRepository()
        {
            var scope = CorpusScope.Load(DiffRunOptions.DefaultScopePath);

            Assert.Equal(ScopeClass.InvalidCode, scope.Classify("src/CompilerTests/Applications/C461/Prg/C461.prg", "Vulcan").Class);
            Assert.Equal(ScopeClass.InvalidCode, scope.Classify("src/CompilerTests/Applications/C469/Prg/C469.prg", "Vulcan").Class);
            Assert.Equal(ScopeClass.InvalidCode, scope.Classify("src/CompilerTests/Applications/C861/Prg/C861.prg", "Vulcan").Class);
            Assert.Equal(ScopeClass.InvalidCode, scope.Classify("src/CompilerTests/Applications/Tester/Prg/tester.prg", "VO").Class);
            Assert.Equal(ScopeClass.ForeignDialect, scope.Classify("src/Runtime/XSharp.VFP.UI/FoxProClassMembers/dumpMembers.PRG", null).Class);
            Assert.Equal(ScopeClass.InScope, scope.Classify("src/Runtime/XSharp.VFP.UI/Form.prg", "XBaseNet").Class);
            Assert.Equal(ScopeClass.InScope, scope.Classify("src/CompilerTests/Applications/C100/Prg/C100.prg", "Core").Class);
            Assert.All(Enumerable.Range(0, scope.Count), i => Assert.False(string.IsNullOrWhiteSpace(scope.Reason(i))));
        }

        [Fact]
        public void EntriesMatchingNothing_ChecksTheGivenFileList()
        {
            var scope = Load("[ { \"files\": \"a/**\", \"class\": \"invalid-code\", \"reason\": \"r\" }," +
                             "  { \"files\": \"b/**\", \"class\": \"foreign-dialect\", \"reason\": \"r\" }," +
                             "  { \"files\": \"c/x.prg\", \"class\": \"invalid-code\", \"reason\": \"r\" } ]");

            Assert.Equal(new[] { 0, 1, 2 }, scope.EntriesMatchingNothing(Array.Empty<string>()));
            Assert.Equal(new[] { 1 }, scope.EntriesMatchingNothing(new[] { "a/1.prg", "c/x.prg" }));
            Assert.Empty(scope.EntriesMatchingNothing(new[] { "a/1.prg", "b/2.prg", "c/x.prg" }));
        }

        [Fact]
        public void EntriesMatchingNothing_RepositoryScopeMatchesTheCorpus()
        {
            var scope = CorpusScope.Load(DiffRunOptions.DefaultScopePath);
            Assert.Empty(scope.EntriesMatchingNothing(CorpusFiles.Files().Select(CorpusFiles.ToRelative)));
        }

        [Fact]
        public void Load_EmptyArray_IsEmptyScope()
        {
            var scope = Load("[]");
            Assert.Equal(0, scope.Count);
            Assert.Equal(ScopeClass.InScope, scope.Classify("a.prg", "Core").Class);
        }

        [Theory]
        [InlineData("[ { \"class\": \"invalid-code\", \"reason\": \"r\" } ]", "files")]
        [InlineData("[ { \"files\": \" \", \"class\": \"invalid-code\", \"reason\": \"r\" } ]", "files")]
        [InlineData("[ { \"files\": \"**\", \"reason\": \"r\" } ]", "class")]
        [InlineData("[ { \"files\": \"**\", \"class\": \"in-scope\", \"reason\": \"r\" } ]", "in-scope")]
        [InlineData("[ { \"files\": \"**\", \"class\": \"maybe\", \"reason\": \"r\" } ]", "maybe")]
        [InlineData("[ { \"files\": \"**\", \"class\": \"invalid-code\" } ]", "reason")]
        [InlineData("[ { \"files\": \"**\", \"class\": \"invalid-code\", \"reason\": \"  \" } ]", "reason")]
        [InlineData("[ { \"files\": 1, \"class\": \"invalid-code\", \"reason\": \"r\" } ]", "files")]
        [InlineData("{ }", "array")]
        [InlineData("[ 1 ]", "object")]
        public void Load_Invalid_ThrowsSetupError(string json, string what)
        {
            var ex = Assert.ThrowsAny<Exception>(() => Load(json));
            Assert.True(DiffRun.IsSetupError(ex));
            Assert.Contains(what, ex.Message);
        }

        [Fact]
        public void Load_MalformedFile_IsSetupError()
        {
            var ex = Assert.ThrowsAny<Exception>(() => Load("[ {"));
            Assert.True(DiffRun.IsSetupError(ex));
            Assert.Contains("not valid JSON", ex.Message);
        }
    }
}
