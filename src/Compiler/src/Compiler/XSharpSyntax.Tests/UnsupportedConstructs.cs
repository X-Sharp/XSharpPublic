//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text.Json;
using XSharp.Syntax.Ide;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Counts, per construct, the corpus files and diagnostics that the parser cannot handle. The
    /// corpus round-trip theory records every file; when all corpus files were recorded the result is written to
    /// Artifacts/parser-spike/unsupported-constructs.json.
    /// </summary>
    public sealed class UnsupportedConstructs
    {
        private sealed class Counter
        {
            public readonly HashSet<string> Files = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
            public int Count;
        }

        private readonly object _lock = new object();
        private readonly Dictionary<string, Counter> _diagnostics = new Dictionary<string, Counter>();
        private readonly Dictionary<string, Counter> _opaque = new Dictionary<string, Counter>();
        private readonly HashSet<string> _files = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
        private readonly HashSet<string> _filesWithDiagnostics = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
        private int _diagnosticCount;
        private int _skippedEntities;

        public int FileCount
        {
            get
            {
                lock (_lock)
                {
                    return _files.Count;
                }
            }
        }

        internal void Record(string path, XsSyntaxTree tree)
        {
            var diagnostics = tree.GetParseDiagnostics();
            var keys = diagnostics.Select(d => ConstructNames.ConstructOf(tree, d)).ToList();
            var opaque = tree.Root.DescendantNodes().OfType<UdcStatementSyntax>().Select(ConstructNames.OpaqueConstructOf).ToList();
            int skippedEntities = tree.Root.DescendantNodes().OfType<SkippedEntitySyntax>().Count();
            lock (_lock)
            {
                _files.Add(path);
                if (diagnostics.Length > 0)
                {
                    _filesWithDiagnostics.Add(path);
                }
                _diagnosticCount += diagnostics.Length;
                _skippedEntities += skippedEntities;
                foreach (var key in keys)
                {
                    Add(_diagnostics, key, path);
                }
                foreach (var key in opaque)
                {
                    Add(_opaque, key, path);
                }
            }
        }

        private static void Add(Dictionary<string, Counter> counters, string key, string path)
        {
            if (!counters.TryGetValue(key, out var counter))
            {
                counter = new Counter();
                counters.Add(key, counter);
            }
            counter.Count++;
            counter.Files.Add(path);
        }

        /// <summary>Writes the JSON report when every corpus file was recorded (a filtered test run writes nothing).</summary>
        public void WriteIfComplete(int expectedFiles, string mode)
        {
            lock (_lock)
            {
                if (_files.Count == 0 || _files.Count < expectedFiles)
                {
                    return;
                }
                var report = new
                {
                    mode,
                    files = _files.Count,
                    filesWithDiagnostics = _filesWithDiagnostics.Count,
                    diagnostics = _diagnosticCount,
                    skippedEntities = _skippedEntities,
                    constructs = _diagnostics.OrderByDescending(p => p.Value.Count).ThenBy(p => p.Key, StringComparer.Ordinal)
                        .Select(p => new { construct = p.Key, files = p.Value.Files.Count, diagnostics = p.Value.Count }).ToList(),
                    opaqueStatements = _opaque.OrderByDescending(p => p.Value.Count).ThenBy(p => p.Key, StringComparer.Ordinal)
                        .Select(p => new { construct = p.Key, files = p.Value.Files.Count, count = p.Value.Count }).ToList(),
                };
                var folder = Path.Combine(Corpus.RepoRoot, "Artifacts", "parser-spike");
                Directory.CreateDirectory(folder);
                File.WriteAllText(Path.Combine(folder, "unsupported-constructs.json"),
                    JsonSerializer.Serialize(report, new JsonSerializerOptions { WriteIndented = true }));
            }
        }
    }

    /// <summary>Class fixture of <see cref="ParserDeclarationTests"/>: writes the report after the corpus theory ran.</summary>
    public sealed class UnsupportedConstructsFixture : IDisposable
    {
        internal void Record(string path, XsSyntaxTree tree) => Corpus.UnsupportedConstructs.Record(path, tree);

        public void Dispose() => Corpus.UnsupportedConstructs.WriteIfComplete(Corpus.Files().Count, nameof(XsParseMode.Ide));
    }
}
