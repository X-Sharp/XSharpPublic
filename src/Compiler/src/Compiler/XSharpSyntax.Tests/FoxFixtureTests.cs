//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.IO;
using System.Linq;
using System.Text.Json.Nodes;
using System.Text.RegularExpressions;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The FoxPro fixture corpus, one .prg per grammar form the repo corpus lacks. The fixtures
    /// are compared through the differential runner on a separate corpus root (the fixture gate):
    /// <c>XSharp.Syntax.Diff.exe --corpus-root FoxFixtures --baseline FoxFixtures/baseline.tsv --allowlist FoxFixtures/allowlist.json
    /// --scope FoxFixtures/scope.json --gate --out &lt;scratch&gt;</c>. The project file is never built.
    /// </summary>
    public sealed class FoxFixtureTests
    {
        /// <summary>One fixture per form, named after the grammar rule of XSharp.g4.</summary>
        private static readonly string[] s_forms =
        {
            // class forms
            "foxclass", "foxclassvars", "foxfield", "foxmethod", "foximplementsclause", "foxaddobjectclause", "foxpemcomattrib", "foxclass-ctor-dtor",
            // statement forms
            "foxlparameters", "foxmemvardecl", "foxdimvardecl", "filewidevar-public", "foxexpressionStmt", "foxtextoutStmt", "doStmt",
            "m-dot-name", "foxdll", "text-endtext", "for-each",
            // existing statements checked in the FoxPro dialect (ENDTRY and ENDWITH are FoxPro keywords)
            "try-endtry", "with-endwith",
            // the main program (XSharp.g4 foxsource)
            "foxsource",
        };

        private static string FixtureFolder => Path.Combine(CorpusFiles.RepoRoot, "src", "Compiler", "src", "Compiler", "XSharpSyntax.Tests", "FoxFixtures");

        [Fact]
        public void EveryFormHasAFixture()
        {
            var files = Directory.GetFiles(FixtureFolder, "*.prg").Select(Path.GetFileNameWithoutExtension)
                .OrderBy(n => n, StringComparer.Ordinal).ToArray();
            Assert.Equal(s_forms.OrderBy(n => n, StringComparer.Ordinal).ToArray(), files);
        }

        [Fact]
        public void ProjectCarriesTheDialectAndEveryFixture()
        {
            var text = File.ReadAllText(Path.Combine(FixtureFolder, "FoxFixtures.xsproj"));
            Assert.Contains("<Dialect>FoxPro</Dialect>", text);
            Assert.Contains("<MemVar>true</MemVar>", text);
            var compiled = Regex.Matches(text, "<Compile\\s+Include=\"([^\"]+)\"").Cast<Match>().Select(m => m.Groups[1].Value)
                .OrderBy(n => n, StringComparer.Ordinal).ToArray();
            Assert.Equal(s_forms.Select(f => f + ".prg").OrderBy(n => n, StringComparer.Ordinal).ToArray(), compiled);
        }

        [Fact]
        public void CorpusRootGivesTheFixturesTheFoxProDialectAndMemvar()
        {
            var files = ExternalCorpus.Files(FixtureFolder);
            Assert.Equal(s_forms.Length, files.Count);
            Assert.All(files, f =>
            {
                Assert.Equal("FoxPro", f.Dialect);
                Assert.Equal(new[] { "dialect:FoxPro", "memvar+" }, f.Options);
            });
        }

        /// <summary>
        /// Drift guard: the fixture allowlist is a copy of the generic entries (<c>"files": "**"</c>) of the main
        /// allowlist of the differential runner, so a change to one of them reaches the fixture gate too.
        /// </summary>
        [Fact]
        public void FixtureAllowlistEqualsTheGenericMainEntries()
        {
            var main = JsonNode.Parse(File.ReadAllText(Path.Combine(CorpusFiles.RepoRoot, "src", "Compiler", "src", "Compiler", "XSharpSyntax.Diff", "allowlist.json")))!.AsArray();
            var fixture = JsonNode.Parse(File.ReadAllText(Path.Combine(FixtureFolder, "allowlist.json")))!.AsArray();
            var generic = main.Where(e => e!["files"]?.GetValue<string>() == "**").ToArray();
            Assert.NotEmpty(generic);
            Assert.Equal(generic.Length, fixture.Count);
            for (int i = 0; i < generic.Length; i++)
            {
                Assert.True(JsonNode.DeepEquals(generic[i], fixture[i]), "fixture allowlist entry " + i + " differs from the main allowlist");
            }
        }
    }
}
