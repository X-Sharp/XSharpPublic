//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using XSharp.LanguageService.Colorizer;
using XSharp.LanguageService.FindReferences;
using XSharp.Settings;
using XSharp.Syntax.Ide;
using XSharpModel;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// S2: a file search of Find All References parses the file once on the new path: the token bridge's parse
    /// (ReferenceDocumentSource.Lex with its parse) is the one the walker takes over for the entities (FindReferencesEngine.ParseEntities,
    /// SourceWalker.Parse(text, FALSE, parse)), with the entities of today's second parse. With the option off nothing changes. The
    /// tests set XSettings.UseNewParser and read process-wide counters: the non-parallel collection.
    /// </summary>
    [Collection(nameof(BridgeLexCounterCollection))]
    public class FindReferencesParseOnceTests
    {
        private static readonly string[] Values = { "dialect:VO" };

        private static readonly string Text = string.Join("\r\n",
            "#define MAXCOUNT 10",
            "// TODO: a comment task",
            "CLASS Foo",
            "    PROPERTY Baz AS INT AUTO",
            "    CONSTRUCTOR(n AS INT)",
            "        SELF:Baz := n",
            "    METHOD Bar(n AS INT) AS STRING",
            "        LOCAL c AS STRING",
            "        DEFAULT n TO MAXCOUNT",
            "        TEXT TO c",
            "        some text",
            "        ENDTEXT",
            "        RETURN c + Bar(n - 1)",
            "END CLASS",
            "FUNCTION Start() AS VOID",
            "    LOCAL o := Foo{1} AS Foo",
            "    ? o:Bar(2)",
            "    RETURN",
            "");

        /// <summary>An IXSharpProject with the given options (SourceWalker reads the project node's options).</summary>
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
            public string DisplayName => "ParseOnce";
            public string IntermediateOutputPath => Path.GetTempPath();
            public string BaseIntermediateOutputPath => Path.GetTempPath();
            public IList<string> GeneratedSourceFileNames => new List<string>();
            public string OutputFile => "ParseOnce.dll";
            public XParseOptions ParseOptions => _options;
            public bool PrefixClassesWithDefaultNamespace => false;
            public string RootNameSpace => "ParseOnce";
            public string Url { get; }
        }

        /// <summary>A file of a new stub project (one per call, so no file of an earlier call holds entities); closed by the caller.</summary>
        private static XFile NewFile(string path, out XProject project)
        {
            var url = Path.Combine(Path.GetTempPath(), "ParseOnce" + Guid.NewGuid().ToString("N") + ".xsproj");
            project = new XProject(new StubProject(XParseOptions.FromVsValues(Values), url));
            return new XFile(path, project);
        }

        private static string Describe(XFile file)
        {
            var lines = new List<string>();
            foreach (var e in file.EntityList)
            {
                lines.Add(string.Join("|", e.Kind, e.Name, e.FullName, e.Range.StartLine, e.Range.StartColumn, e.Range.EndLine, e.Range.EndColumn,
                    e.Interval.Start, e.Interval.Stop, (e as XSourceMemberSymbol)?.SourceCode, (e as XSourceTypeSymbol)?.SourceCode));
            }
            foreach (var task in file.CommentTasks ?? new List<XCommentTask>())
            {
                lines.Add(string.Join("|", "task", task.Line, task.Column, task.Priority, task.Comment));
            }
            return string.Join("\n", lines);
        }

        /// <summary>Runs <paramref name="body"/> with the new-parser option and the TODO comment token set; restores both.</summary>
        private static void WithSettings(bool useNewParser, Action body)
        {
            bool old = XSettings.UseNewParser;
            var tokens = XSolution.CommentTokens.ToList();
            XSettings.UseNewParser = useNewParser;
            XSolution.SetCommentTokens(new List<XCommentToken> { new XCommentToken("TODO", 2) });
            try
            {
                body();
            }
            finally
            {
                XSettings.UseNewParser = old;
                XSolution.SetCommentTokens(tokens);
            }
        }

        /// <summary>Today's entity parse of a file search: the walker parses the text itself (ParseEntities without a parse).</summary>
        private static string TodaysEntities(string path)
        {
            var file = NewFile(path, out var project);
            try
            {
                FindReferencesEngine.ParseEntities(file, Text, null);
                return Describe(file);
            }
            finally
            {
                project.Close();
            }
        }

        [Fact]
        public void NewPath_OneParse_SameEntitiesAsTheSecondParse()
        {
            const string path = @"C:\Test\ParseOnce.prg";
            WithSettings(true, () =>
            {
                int parses = XsIdeDocument.FullParses;
                var today = TodaysEntities(path);
                // today: the walker's own parse, besides the bridge's
                Assert.Equal(1, XsIdeDocument.FullParses - parses);
                Assert.Contains("METHOD|BAR", today.ToUpperInvariant());
                Assert.Contains("task|", today);

                var file = NewFile(path, out var project);
                try
                {
                    parses = XsIdeDocument.FullParses;
                    int lexes = TokenSeamCounters.BridgeLex;
                    var tokens = ReferenceDocumentSource.Lex(file, Text, out var parse);
                    FindReferencesEngine.ParseEntities(file, Text, parse);

                    Assert.NotNull(parse);
                    Assert.Equal(1, TokenSeamCounters.BridgeLex - lexes);
                    Assert.Equal(1, XsIdeDocument.FullParses - parses);
                    Assert.Equal(today, Describe(file));
                    // the tokens are the bridge's as before
                    SeamFixtures.AssertSameTokens(TokenBridge.Lex(file, Text), tokens, "bridge");
                }
                finally
                {
                    project.Close();
                }
            });
        }

        [Fact]
        public void NewPath_ParseOfAnotherPath_WalkerParsesItself()
        {
            const string path = @"C:\Test\ParseOnceOwn.prg";
            WithSettings(true, () =>
            {
                var today = TodaysEntities(path);
                var file = NewFile(path, out var project);
                try
                {
                    // a parse for another path (its includes and rule locations): not taken over
                    TreeTokenSource.WholeFile(Text, @"C:\Test\Other.prg", "VO", Values, true, out var other);
                    int parses = XsIdeDocument.FullParses;
                    FindReferencesEngine.ParseEntities(file, Text, other);
                    Assert.Equal(1, XsIdeDocument.FullParses - parses);
                    Assert.Equal(today, Describe(file));
                }
                finally
                {
                    project.Close();
                }
            });
        }

        [Fact]
        public void OptionOff_NoParse_OldEntities()
        {
            const string path = @"C:\Test\ParseOnceOff.prg";
            WithSettings(false, () =>
            {
                var today = TodaysEntities(path);
                var file = NewFile(path, out var project);
                try
                {
                    int parses = XsIdeDocument.FullParses;
                    int lexes = TokenSeamCounters.BridgeLex;
                    var tokens = ReferenceDocumentSource.Lex(file, Text, out var parse);
                    FindReferencesEngine.ParseEntities(file, Text, parse);

                    Assert.Null(parse);
                    Assert.Equal(0, XsIdeDocument.FullParses - parses);
                    Assert.Equal(0, TokenSeamCounters.BridgeLex - lexes);
                    Assert.Equal(today, Describe(file));
                    Assert.Contains("METHOD|BAR", today.ToUpperInvariant());
                    Assert.Equal(SeamFixtures.Show(ReferenceDocumentSource.Lex(file, Text)), SeamFixtures.Show(tokens));
                }
                finally
                {
                    project.Close();
                }
            });
        }
    }
}
