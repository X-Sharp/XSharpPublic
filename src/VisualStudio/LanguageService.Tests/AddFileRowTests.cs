using System;
using System.Collections.Generic;
using System.IO;
using XSharpModel;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// XProject.AddFile deletes the database row of a file that cannot be compiled, so that a source file with
    /// BuildAction != Compile leaves intellisense. Files that cannot contain code (resources, binaries) keep their row:
    /// deleting it only made the ModelWalker insert and update it again each time the solution opened.
    /// </summary>
    public class AddFileRowTests : IDisposable
    {
        private sealed class FakeProject : IXSharpProject
        {
            private readonly XParseOptions parseOptions = XParseOptions.FromVsValues(new List<string> { "dialect:Core" });

            internal FakeProject(string url) { Url = url; }

            public string Url { get; }
            public string DisplayName => Path.GetFileNameWithoutExtension(Url);
            public string IntermediateOutputPath => "";
            public string BaseIntermediateOutputPath => "";
            public string OutputFile => "";
            public XParseOptions ParseOptions => parseOptions;
            public bool PrefixClassesWithDefaultNamespace => false;
            public string RootNameSpace => "";
            public IList<string> GeneratedSourceFileNames => new List<string>();

            public void AddFileNode(string fileName) { }
            public void DeleteFileNode(string fileName) { }
            public void ClearIntellisenseErrors(string fileName) { }
            public List<IXErrorPosition> GetIntellisenseErrors(string filename) => new List<IXErrorPosition>();
            public void AddIntellisenseError(XError error) { }
            public bool HasFileNode(string fileName) => true;
        }

        private readonly string folder;
        private readonly string solution;
        private readonly string projectFile;

        public AddFileRowTests()
        {
            folder = Path.Combine(Path.GetTempPath(), "XSharpAddFileRowTests_" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(folder);
            solution = Path.Combine(folder, "Test.sln");
            projectFile = Path.Combine(folder, "Test.xsproj");
        }

        public void Dispose()
        {
            XSolution.Close();
            try { Directory.Delete(folder, true); } catch (IOException) { } catch (UnauthorizedAccessException) { }
        }

        private string Source(string name)
        {
            var path = Path.Combine(folder, name);
            File.WriteAllText(path, "FUNCTION " + Path.GetFileNameWithoutExtension(name) + "() AS VOID\r\nRETURN\r\n");
            return path;
        }

        /// <summary>Opens the solution with one project that has the given files.</summary>
        private XProject Open(params string[] files)
        {
            XSolution.Open(solution);
            var project = new XProject(new FakeProject(projectFile));
            foreach (var file in files)
                project.AddFile(file);
            return project;
        }

        /// <summary>A first session that stores the files, as the ModelWalker does, and closes the solution.</summary>
        private Dictionary<string, long> FirstSession(params string[] files)
        {
            var project = Open(files);
            var ids = new Dictionary<string, long>();
            foreach (var file in files)
            {
                var xFile = project.FindXFile(file);
                XDatabase.Update(xFile);
                ids[file] = xFile.Id;
            }
            XSolution.Close();
            return ids;
        }

        [Fact]
        public void FileWithoutCodeKeepsItsRowWhenTheProjectOpens()
        {
            var resource = Source("form.resx");
            var ids = FirstSession(resource);

            var project = Open(resource);
            var xFile = project.FindXFile(resource);

            Assert.Equal(ids[resource], xFile.Id);
            Assert.False(xFile.UpdatedOnDisk);
        }

        [Fact]
        public void SourceFileThatIsNotCompiledLosesItsRowWhenTheProjectOpens()
        {
            // BuildAction != Compile: what an earlier parse stored must go (#1630)
            var a = Source("a.prg");
            FirstSession(a);
            XSolution.Open(solution);
            var project = new XProject(new FakeProject(projectFile));

            project.AddFile(a, XFileType.Other);

            Assert.True(project.FindXFile(a).UpdatedOnDisk);
        }
    }
}
