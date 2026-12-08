//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Security.Cryptography;
using System.Text;
using XSharp.Syntax.Ide;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Output guard for the IDE adapter : one hash per repo corpus file of the whole
    /// <see cref="IdeParseResult"/> (IdeFile JSON, comments, include files), for the editor and the walker options.
    /// </summary>
    public class AdapterOutputTests
    {
        private const string WriteVariable = "XS_WRITE_ADAPTER_HASHES";

        private static string FixturePath => Path.Combine(IdeGoldenTests.FixtureDir, "adapter-output.tsv");

        internal static IdeParseOptions OptionsFor(string path, bool editor)
        {
            var dialect = CorpusFiles.DialectFor(path);
            // a FoxPro file with its project's parse option values (they start with "dialect:FoxPro")
            var values = CorpusFiles.OptionValuesFor(path);
            return new IdeParseOptions
            {
                Dialect = dialect,
                VsValues = values.Count > 0 ? values : new[] { "dialect:" + dialect },
                SourcePath = path,
                Blocks = editor,
                Locals = false,
                Comments = true,
            };
        }

        /// <summary>The canonical text that is hashed: the IdeFile JSON (Path made relative), the comments, the include file names.</summary>
        internal static string Snapshot(IdeParseResult result, string relativePath)
        {
            var file = result.File;
            var oldPath = file.Path;
            var w = new StringWriter();
            try
            {
                file.Path = relativePath;
                IdeJson.Write(file, w);
            }
            finally
            {
                file.Path = oldPath;
            }
            foreach (var c in result.Comments)
            {
                w.Write("\n" + c.Line + "|" + c.Column + "|" + c.MultiLine + "|" + c.Inactive + "|"
                    + c.Text.Replace("\r", "\\r").Replace("\n", "\\n"));
            }
            foreach (var i in result.IncludeFiles)
            {
                w.Write("\n" + Path.GetFileName(i));
            }
            return w.ToString();
        }

        private static string Hash(string text)
        {
            using var sha = SHA256.Create();
            return BitConverter.ToString(sha.ComputeHash(Encoding.UTF8.GetBytes(text))).Replace("-", "");
        }

        private static List<string> Lines()
        {
            var lines = new List<string>();
            foreach (var path in Corpus.Files().Where(f => Corpus.KnownGapReason(f) == null))
            {
                var rel = Corpus.ToRelative(path);
                var text = File.ReadAllText(path);
                foreach (var editor in new[] { true, false })
                {
                    var name = editor ? "editor" : "walker";
                    var result = XsIdeDocument.Parse(text, OptionsFor(path, editor)).Current;
                    var value = result.File.Crash != null ? "CRASH" : Hash(Snapshot(result, rel));
                    lines.Add(rel + "\t" + name + "\t" + value);
                }
            }
            lines.Sort(StringComparer.Ordinal);
            return lines;
        }

        [Fact]
        public void Corpus_MatchesRecordedHashes()
        {
            var actual = Lines();
            if (Environment.GetEnvironmentVariable(WriteVariable) == "1")
            {
                File.WriteAllText(FixturePath, string.Concat(actual.Select(l => l + "\r\n")), new UTF8Encoding(false));
                Assert.True(false, "fixture written");
            }
            var expected = File.ReadAllLines(FixturePath, Encoding.UTF8).Where(l => l.Length > 0).ToList();
            if (!expected.SequenceEqual(actual))
            {
                var differing = expected.Except(actual).Concat(actual.Except(expected))
                    .Select(l => string.Join(" ", l.Split('\t').Take(2))).Distinct().Take(3).ToList();
                Assert.True(false, "adapter output differs from the recorded hashes (" + expected.Count + " recorded, " + actual.Count
                    + " now); first differences: " + string.Join("; ", differing));
            }
        }
    }
}
