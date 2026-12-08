//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Reflection;
using XSharp.LanguageService.FindReferences;
using XSharp.Settings;
using XSharpModel;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// No old-lexer fallback: with the new parser on, a failed parse of a file leaves the file's code model
    /// entries alone (last good, or none) and neither SourceWalker.Lex nor XsParser runs. The failure is made by the
    /// ForceNewParserFailure test hook (path with ".forcefail."). There is no counter of VSParser lexes in the walker, so the tests
    /// parse a different text on the failing parse: the old fallback would have replaced the entities with those of that text.
    /// They set XSettings statics: the non-parallel collection.
    /// </summary>
    [Collection(nameof(BridgeLexCounterCollection))]
    public class SourceWalkerFallbackTests
    {
        private static readonly string[] Values = { "dialect:VO" };

        private const string GoodText =
            "FUNCTION Good() AS VOID\r\n    RETURN\r\n";

        private const string OtherText =
            "FUNCTION Other() AS VOID\r\n    RETURN\r\nFUNCTION More() AS VOID\r\n    RETURN\r\n";

        private sealed class StubProject : IXSharpProject
        {
            private readonly XParseOptions _options;

            internal StubProject(XParseOptions options, string url)
            {
                _options = options;
                Url = url;
            }

            public void AddFileNode(string fileName) { }
            public void DeleteFileNode(string fileName) { }
            public void ClearIntellisenseErrors(string fileName) { }
            public List<IXErrorPosition> GetIntellisenseErrors(string filename) => new List<IXErrorPosition>();
            public void AddIntellisenseError(XError error) { }
            public bool HasFileNode(string fileName) => true;
            public string DisplayName => "WalkerFallback";
            public string IntermediateOutputPath => Path.GetTempPath();
            public string BaseIntermediateOutputPath => Path.GetTempPath();
            public IList<string> GeneratedSourceFileNames => new List<string>();
            public string OutputFile => "WalkerFallback.dll";
            public XParseOptions ParseOptions => _options;
            public bool PrefixClassesWithDefaultNamespace => false;
            public string RootNameSpace => "WalkerFallback";
            public string Url { get; }
        }

        private static XFile NewFile(out XProject project)
        {
            var url = Path.Combine(Path.GetTempPath(), "WalkerFallback" + Guid.NewGuid().ToString("N") + ".xsproj");
            project = new XProject(new StubProject(XParseOptions.FromVsValues(Values), url));
            return new XFile(@"C:\Test\Walker.forcefail.prg", project);
        }

        private static string Names(XFile file) => string.Join(",", file.EntityList.Select(e => e.Name));

        private static void WithHook(Action body)
        {
            bool useNew = XSettings.UseNewParser, force = XSettings.ForceNewParserFailure, log = XSettings.EnableParseLog;
            XSettings.UseNewParser = true;
            XSettings.EnableParseLog = true;
            try
            {
                body();
            }
            finally
            {
                XSettings.UseNewParser = useNew;
                XSettings.ForceNewParserFailure = force;
                XSettings.EnableParseLog = log;
            }
        }

        [Fact]
        public void SourceWalker_ParseFails_KeepsEntities()
        {
            WithHook(() =>
            {
                var file = NewFile(out var project);
                try
                {
                    XSettings.ForceNewParserFailure = false;
                    FindReferencesEngine.ParseEntities(file, GoodText, null);
                    Assert.Equal("Good", Names(file));

                    int fallbacks = XSettings.NewParserFallbacks;
                    XSettings.ForceNewParserFailure = true;
                    FindReferencesEngine.ParseEntities(file, OtherText, null);

                    Assert.Equal(1, XSettings.NewParserFallbacks - fallbacks);
                    Assert.Equal("Good", Names(file));
                }
                finally
                {
                    project.Close();
                }
            });
        }

        [Fact]
        public void SourceWalker_FirstParseFails_NoEntitiesNoThrow()
        {
            WithHook(() =>
            {
                var file = NewFile(out var project);
                try
                {
                    XSettings.ForceNewParserFailure = true;
                    int fallbacks = XSettings.NewParserFallbacks;
                    FindReferencesEngine.ParseEntities(file, OtherText, null);
                    Assert.Equal(1, XSettings.NewParserFallbacks - fallbacks);
                    Assert.Empty(file.EntityList);
                }
                finally
                {
                    project.Close();
                }
            });
        }

        /// <summary>Review fix: XProject.GetGlobalMembers (global functions and defines of the code model) parses the members' source
        /// with a fresh walker; after a failure of the new parser its list is empty, which must give no result, not an exception.
        /// The file is added to the project, so that GetGlobalMembers finds it and the new parser really runs (and fails): without
        /// it the walker has no file, parses nothing, and the option-off path's exception is kept unchanged.</summary>
        [Fact]
        public void GetGlobalMembers_ParseFails_ReturnsNullNoThrow()
        {
            WithHook(() =>
            {
                var file = NewFile(out var project);
                try
                {
                    project.AddFile(file.FullPath);
                    Assert.NotNull(project.FindXFile(file.FullPath));
                    int fallbacks = XSettings.NewParserFallbacks;
                    XSettings.ForceNewParserFailure = true;
                    var element = new XDbResult
                    {
                        FileName = file.FullPath,
                        MemberName = "Good",
                        Kind = Kind.Function,
                        SourceCode = GoodText,
                    };
                    var method = typeof(XProject).GetMethod("GetGlobalMembers", BindingFlags.Instance | BindingFlags.NonPublic);
                    Assert.NotNull(method);
                    var result = method.Invoke(project, new object[] { new List<XDbResult> { element } });
                    Assert.Null(result);
                    Assert.Equal(1, XSettings.NewParserFallbacks - fallbacks);
                }
                finally
                {
                    project.Close();
                }
            });
        }
    }
}
