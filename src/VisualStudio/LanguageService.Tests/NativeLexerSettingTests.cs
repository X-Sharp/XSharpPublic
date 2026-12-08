//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using XSharp.LanguageService.Colorizer;
using XSharp.Settings;
using XSharpModel;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// The "native lexer" setting, fixed per session like the new-parser option, reaches the new parser through
    /// the walker (SourceWalker.NewDocument) and the token bridge (TreeTokenSource.WholeFileOptions). The tests set XSettings
    /// statics: the non-parallel collection.
    /// </summary>
    [Collection(nameof(BridgeLexCounterCollection))]
    public class NativeLexerSettingTests
    {
        private const string Text = "FUNCTION Start() AS VOID\r\n    RETURN\r\n";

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
            public string DisplayName => "NativeLexerSetting";
            public string IntermediateOutputPath => Path.GetTempPath();
            public string BaseIntermediateOutputPath => Path.GetTempPath();
            public IList<string> GeneratedSourceFileNames => new List<string>();
            public string OutputFile => "NativeLexerSetting.dll";
            public XParseOptions ParseOptions => _options;
            public bool PrefixClassesWithDefaultNamespace => false;
            public string RootNameSpace => "NativeLexerSetting";
            public string Url { get; }
        }

        [Theory]
        [InlineData("{}", true)]
        [InlineData("{\"UseNativeLexer\": false}", false)]
        [InlineData("{\"UseNativeLexer\": true}", true)]
        [InlineData("{\"UseNewParser\": true, \"UseNativeLexer\":False}", false)]
        public void NativeLexerFromJson_Cases(string json, bool expected)
        {
            Assert.Equal(expected, XSettings.NativeLexerFromJson(json));
        }

        /// <summary>The first call per session fixes the setting; a later call changes nothing (the change needs a restart).</summary>
        [Fact]
        public void FixUseNativeLexer_SecondCallChangesNothing()
        {
            bool old = XSettings.UseNativeLexer;
            try
            {
                XSettings.FixUseNativeLexer(!old);
                bool fixedValue = XSettings.UseNativeLexer;
                XSettings.FixUseNativeLexer(!fixedValue);
                Assert.Equal(fixedValue, XSettings.UseNativeLexer);
            }
            finally
            {
                XSettings.UseNativeLexer = old;
            }
        }

        [Fact]
        public void SourceWalker_NewDocument_PassesSwitch()
        {
            bool useNew = XSettings.UseNewParser, native = XSettings.UseNativeLexer;
            var url = Path.Combine(Path.GetTempPath(), "NativeLexerSetting" + Guid.NewGuid().ToString("N") + ".xsproj");
            var project = new XProject(new StubProject(XParseOptions.FromVsValues(new[] { "dialect:Core" }), url));
            try
            {
                XSettings.UseNewParser = true;
                var file = new XFile(@"C:\Test\NativeLexerSetting.prg", project);
                using (var walker = new SourceWalker(file, false))
                {
                    XSettings.UseNativeLexer = false;
                    Assert.Equal("antlr:off", walker.ParseText(Text, false, false).LexRoute);
                    XSettings.UseNativeLexer = true;
                    Assert.Equal("native", walker.ParseText(Text, false, false).LexRoute);
                }
            }
            finally
            {
                XSettings.UseNewParser = useNew;
                XSettings.UseNativeLexer = native;
                project.Close();
            }
        }

        [Fact]
        public void WholeFile_PassesSwitch()
        {
            bool native = XSettings.UseNativeLexer;
            try
            {
                foreach (var value in new[] { false, true })
                {
                    XSettings.UseNativeLexer = value;
                    Assert.Equal(value, TreeTokenSource.WholeFileOptions("test.prg", "Core", null, true).NativeLexer);
                }
            }
            finally
            {
                XSettings.UseNativeLexer = native;
            }
        }
    }
}
