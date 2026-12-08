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
    /// <summary>
    /// The external corpus mode of the differential runner: the files and parse options of the
    /// projects under a folder, and that both sides parse with them.
    /// </summary>
    public class ProjectOptionsTests
    {
        private static string TempDir()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-project-options-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(dir);
            return dir;
        }

        private const string Project =
            "<Project>\r\n" +
            "  <PropertyGroup>\r\n" +
            "    <Dialect>VO</Dialect>\r\n" +
            "    <NoStandardDefs>true</NoStandardDefs>\r\n" +
            "    <DefineConstants>$(DefineConstants);A;B</DefineConstants>\r\n" +
            "    <IncludePaths>inc1;inc2;$(XSharpIncludeDir)</IncludePaths>\r\n" +
            "  </PropertyGroup>\r\n" +
            "  <ItemGroup>\r\n" +
            "    <Compile Include=\"x.prg\" />\r\n" +
            "    <Compile Include=\"sub\\*.prg\" />\r\n" +
            "    <Compile Include=\"missing.prg\" />\r\n" +
            "  </ItemGroup>\r\n" +
            "</Project>\r\n";

        [Fact]
        public void ReadsDialectNoStdDefsDefinesIncludes()
        {
            var dir = TempDir();
            try
            {
                var project = Path.Combine(dir, "p.xsproj");
                File.WriteAllText(project, Project);
                File.WriteAllText(Path.Combine(dir, "x.prg"), "FUNCTION F() AS VOID\r\n");
                var options = ExternalCorpus.ProjectOptions(project);
                Assert.Equal(new[] { "dialect:VO", "nostddefs+", "d:A;B", "i:" + Path.Combine(dir, "inc1"), "i:" + Path.Combine(dir, "inc2") }, options);
                var files = ExternalCorpus.Files(dir);
                var file = Assert.Single(files);
                Assert.Equal(Path.Combine(dir, "x.prg"), file.Path, StringComparer.OrdinalIgnoreCase);
                Assert.Equal("VO", file.Dialect);
                Assert.Equal(options, file.Options);
            }
            finally
            {
                Directory.Delete(dir, true);
            }
        }

        /// <summary>
        /// "memvar+" is passed only for a FoxPro project with MemVar true. A VO project with MemVar true and a
        /// FoxPro project without MemVar (or with MemVar false) keep the options they always had.
        /// </summary>
        [Theory]
        [InlineData("VO", "<MemVar>true</MemVar>", "dialect:VO")]
        [InlineData("FoxPro", "", "dialect:FoxPro")]
        [InlineData("FoxPro", "<MemVar>false</MemVar>", "dialect:FoxPro")]
        [InlineData("FoxPro", "<MemVar>true</MemVar>", "dialect:FoxPro|memvar+")]
        public void ProjectOptions_MemvarOnlyForFoxProWithMemVar(string dialect, string memVar, string expected)
        {
            var dir = TempDir();
            try
            {
                var project = Path.Combine(dir, "p.xsproj");
                File.WriteAllText(project, "<Project><PropertyGroup><Dialect>" + dialect + "</Dialect>" + memVar + "</PropertyGroup></Project>");
                Assert.Equal(expected, string.Join("|", ExternalCorpus.ProjectOptions(project)));
            }
            finally
            {
                Directory.Delete(dir, true);
            }
        }

        [Fact]
        public void Files_SkipsWorktreeCopiesAndBuildFolders()
        {
            var dir = TempDir();
            try
            {
                foreach (var sub in new[] { "", Path.Combine(".claude", "worktrees", "w1"), "bin", "obj" })
                {
                    var folder = Path.Combine(dir, sub);
                    Directory.CreateDirectory(folder);
                    File.WriteAllText(Path.Combine(folder, "p.xsproj"), Project);
                    File.WriteAllText(Path.Combine(folder, "x.prg"), "FUNCTION F() AS VOID\r\n");
                }
                var file = Assert.Single(ExternalCorpus.Files(dir));
                Assert.Equal(Path.Combine(dir, "x.prg"), file.Path, StringComparer.OrdinalIgnoreCase);
            }
            finally
            {
                Directory.Delete(dir, true);
            }
        }

        /// <summary>A define of the project reaches both the old (XsParserBaseline dump) and the new side.</summary>
        [BaselineExeFact]
        public void OptionsFromProjects_ReachBothSides()
        {
            var dir = TempDir();
            try
            {
                File.WriteAllText(Path.Combine(dir, "p.xsproj"),
                    "<Project><PropertyGroup><Dialect>VO</Dialect><DefineConstants>FOO</DefineConstants></PropertyGroup>" +
                    "<ItemGroup><Compile Include=\"x.prg\" /></ItemGroup></Project>");
                File.WriteAllText(Path.Combine(dir, "x.prg"), "#ifdef FOO\r\nFUNCTION A() AS VOID\r\n#else\r\nFUNCTION B() AS VOID\r\n#endif\r\n");
                var options = new DiffRunOptions
                {
                    CorpusRoot = dir,
                    OutDir = Path.Combine(dir, "out"),
                    NoOracle = true,
                    UpdateBaseline = true,
                    BaselinePath = Path.Combine(dir, "baseline.tsv"),
                    AllowlistPath = Path.Combine(dir, "allowlist.json"),
                };
                var result = DiffRun.Run(options);
                var oldJson = File.ReadAllText(Path.Combine(dir, "out", "old", "00000.json"));
                var newJson = File.ReadAllText(Path.Combine(dir, "out", "new", "00000.json"));
                Assert.Contains("\"name\": \"A\"", oldJson);
                Assert.DoesNotContain("\"name\": \"B\"", oldJson);
                Assert.Contains("\"name\": \"A\"", newJson);
                Assert.DoesNotContain("\"name\": \"B\"", newJson);
                Assert.DoesNotContain(result.Diffs, d => d.Category == DiffCategory.Mismatch);
            }
            finally
            {
                Directory.Delete(dir, true);
            }
        }
    }
}
