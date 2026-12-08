//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.Linq;
using System.Text;
using System.Text.Json;
using XSharp.Syntax.Ide;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The old-side goldens: IdeFixtures\golden\&lt;name&gt;.old.json, written by "XsParserBaseline dump" (XsParser) from
    /// IdeFixtures\&lt;name&gt;.prg. Regenerate them from the repo root with a list file of "&lt;dialect&gt;TAB&lt;repo-relative path&gt;"
    /// lines (dialect from the fixture's first line) and DEVPATH set, see XsParserBaseline\BaselineDump.prg.
    /// </summary>
    public class IdeGoldenTests
    {
        private const string DialectPrefix = "// dialect: ";
        private static readonly UTF8Encoding StrictUtf8 = new UTF8Encoding(false, true);

        internal static string FixtureDir => Path.Combine(Corpus.RepoRoot, "src", "Compiler", "src", "Compiler", "XSharpSyntax.Tests", "IdeFixtures");

        /// <summary>
        /// The fixture with broken directive lines. Today's preprocessor throws on it (no excluded code, no
        /// includes); the native path drops only those lines. Tests about today's preprocessor output, or that require both switch
        /// positions to agree, leave it out.
        /// </summary>
        internal static bool IsBrokenDirectivesFixture(string path)
            => string.Equals(Path.GetFileNameWithoutExtension(path), "oi238_broken_directives", StringComparison.OrdinalIgnoreCase);

        public static IEnumerable<object[]> Fixtures()
        {
            return Directory.GetFiles(FixtureDir, "*.prg")
                .Select(Path.GetFileNameWithoutExtension)
                .OrderBy(n => n, StringComparer.Ordinal)
                .Select(n => new object[] { n! });
        }

        /// <summary>The dialect named on the first line of a fixture ("// dialect: Core").</summary>
        internal static string DialectOf(string fixturePath)
        {
            var first = File.ReadLines(fixturePath).First();
            Assert.StartsWith(DialectPrefix, first);
            return first.Substring(DialectPrefix.Length).Trim();
        }

        [Theory]
        [MemberData(nameof(Fixtures))]
        public void Goldens_ExistAndRead(string name)
        {
            var source = Path.Combine(FixtureDir, name + ".prg");
            var golden = Path.Combine(FixtureDir, "golden", name + ".old.json");
            Assert.True(File.Exists(golden), "missing golden " + golden);

            var bytes = File.ReadAllBytes(golden);
            var text = StrictUtf8.GetString(bytes);
            Assert.False(text.Length > 0 && text[0] == '﻿', "the golden starts with a BOM");
            var file = IdeJsonReader.Read(new StringReader(text));

            Assert.NotEmpty(file.Entities);
            Assert.Null(file.Crash);
            Assert.Equal(Corpus.ToRelative(source), file.Path);
            Assert.Equal(DialectOf(source), file.Dialect);
            // Schema guard (spec 6.4): the C# writer reproduces the X# writer's output byte for byte
            var written = new StringWriter();
            IdeJson.Write(file, written);
            Assert.Equal(text, written.ToString());

            // Key pin: the X# writer keys the locals with IdeKeys.EntityKey, occurrence per (ParentPath, Kind, Name) in document order
            var keys = EntityKeys(file.Entities);
            foreach (var key in file.LocalsByEntity.Keys)
            {
                Assert.Contains(key, keys);
            }
        }

        /// <summary>IdeKeys.EntityKey of every entity, in document order.</summary>
        private static List<string> EntityKeys(List<IdeEntity> entities)
        {
            var counts = new Dictionary<(string, string, string), int>();
            var keys = new List<string>();
            foreach (var e in entities)
            {
                var part = (e.ParentPath ?? "", e.Kind ?? "", e.Name ?? "");
                counts.TryGetValue(part, out int occurrence);
                counts[part] = occurrence + 1;
                keys.Add(IdeKeys.EntityKey(e, occurrence));
            }
            return keys;
        }

        /// <summary>
        /// Golden freshness: XsParserBaseline dump, run the way the goldens were generated (from the repo root with
        /// repo-relative paths, DEVPATH set), reproduces every golden byte for byte.
        /// </summary>
        [BaselineExeFact]
        public void Goldens_AreFresh()
        {
            var work = Path.Combine(Path.GetTempPath(), "xs-ide-golden-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(work);
            try
            {
                var fixtures = Directory.GetFiles(FixtureDir, "*.prg").OrderBy(p => p, StringComparer.Ordinal).ToList();
                var list = Path.Combine(work, "list.txt");
                File.WriteAllLines(list, fixtures.Select(p => DialectOf(p) + "\t" + Corpus.ToRelative(p)));
                var output = Path.Combine(work, "out");
                RunDump(list, output, Corpus.RepoRoot);
                for (int i = 0; i < fixtures.Count; i++)
                {
                    var name = Path.GetFileNameWithoutExtension(fixtures[i]);
                    var dumped = File.ReadAllBytes(Path.Combine(output, i.ToString("D5", System.Globalization.CultureInfo.InvariantCulture) + ".json"));
                    var golden = File.ReadAllBytes(Path.Combine(FixtureDir, "golden", name + ".old.json"));
                    Assert.True(dumped.SequenceEqual(golden), "golden/" + name + ".old.json is stale: XsParserBaseline dump now writes\n" + Encoding.UTF8.GetString(dumped));
                }
            }
            finally
            {
                Directory.Delete(work, true);
            }
        }

        [BaselineExeFact]
        public void Dump_IsDeterministic()
        {
            var work = Path.Combine(Path.GetTempPath(), "xs-ide-dump-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(work);
            try
            {
                var list = Path.Combine(work, "list.txt");
                var fixtures = Directory.GetFiles(FixtureDir, "*.prg").OrderBy(p => p, StringComparer.Ordinal).ToList();
                File.WriteAllLines(list, fixtures.Select(p => DialectOf(p) + "\t" + p));
                var first = Path.Combine(work, "first");
                var second = Path.Combine(work, "second");
                RunDump(list, first);
                RunDump(list, second);

                var names = Directory.GetFiles(first).Select(Path.GetFileName).OrderBy(n => n, StringComparer.Ordinal).ToList();
                Assert.Equal(fixtures.Count + 1, names.Count);  // one per fixture plus dump-info.json
                Assert.Equal(names, Directory.GetFiles(second).Select(Path.GetFileName).OrderBy(n => n, StringComparer.Ordinal).ToList());
                foreach (var n in names)
                {
                    Assert.True(File.ReadAllBytes(Path.Combine(first, n!)).SequenceEqual(File.ReadAllBytes(Path.Combine(second, n!))), n + " differs between two runs");
                }

                // the dev-built XSharp.VSParser and XSharp.CodeModel were loaded, not the GAC copies
                using var info = JsonDocument.Parse(File.ReadAllText(Path.Combine(first, "dump-info.json")));
                foreach (var dll in new[] { "vsParserDll", "codeModelDll" })
                {
                    var location = info.RootElement.GetProperty(dll).GetString()!;
                    Assert.DoesNotContain(@"\GAC_MSIL\", location, StringComparison.OrdinalIgnoreCase);
                    Assert.StartsWith(BaselineExe.DevPath, location, StringComparison.OrdinalIgnoreCase);
                }
                Assert.Equal(fixtures.Count, info.RootElement.GetProperty("files").GetInt32());
            }
            finally
            {
                Directory.Delete(work, true);
            }
        }

        private static void RunDump(string list, string outDir, string? workingDirectory = null)
        {
            var psi = new ProcessStartInfo(BaselineExe.Path!, "dump \"" + list + "\" \"" + outDir + "\"")
            {
                WorkingDirectory = workingDirectory ?? "",
                UseShellExecute = false,
                RedirectStandardOutput = true,
                RedirectStandardError = true,
                CreateNoWindow = true,
            };
            psi.Environment["DEVPATH"] = BaselineExe.DevPath;
            using var process = Process.Start(psi)!;
            var stderr = process.StandardError.ReadToEndAsync();
            var stdout = process.StandardOutput.ReadToEnd();
            process.WaitForExit();
            Assert.True(process.ExitCode == 0, "XsParserBaseline dump failed (" + process.ExitCode + "): " + stderr.Result + stdout);
        }
    }

    /// <summary>The built XsParserBaseline.exe (Debug, else Release) and the DEVPATH it runs with (Artifacts\Shared\&lt;configuration&gt;\).</summary>
    internal static class BaselineExe
    {
        private static readonly Lazy<(string? Path, string DevPath)> s_exe = new Lazy<(string?, string)>(Find);

        public static string? Path => s_exe.Value.Path;

        /// <summary>The folder with the dev-built XSharp.VSParser.dll and XSharp.CodeModel.dll, with a trailing backslash.</summary>
        public static string DevPath => s_exe.Value.DevPath;

        private static (string?, string) Find()
        {
            foreach (var configuration in new[] { "Debug", "Release" })
            {
                var exe = System.IO.Path.Combine(Corpus.RepoRoot, "Artifacts", "bin", "XsParserBaseline", configuration, "XsParserBaseline.exe");
                if (File.Exists(exe))
                {
                    return (exe, System.IO.Path.Combine(Corpus.RepoRoot, "Artifacts", "Shared", configuration) + System.IO.Path.DirectorySeparatorChar);
                }
            }
            return (null, "");
        }
    }

    /// <summary>A fact that is skipped, with the reason, when XsParserBaseline.exe has not been built.</summary>
    public sealed class BaselineExeFactAttribute : FactAttribute
    {
        public BaselineExeFactAttribute()
        {
            if (BaselineExe.Path == null)
            {
                Skip = "XsParserBaseline.exe is not built (Artifacts\\bin\\XsParserBaseline\\<configuration>); build XSharpSyntax.Bench without SkipXsParserBaseline";
            }
        }
    }
}
