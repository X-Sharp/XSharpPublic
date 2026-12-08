//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis.XSharp;

namespace XSharp.Syntax.Bench
{
    /// <summary>
    /// The benchmark corpus, the same files and dialects as XSharpSyntax.Tests' Corpus:
    /// src\CompilerTests\Applications\**\*.prg and src\Runtime\**\*.prg (without bin/obj); VO dialect for
    /// src\Runtime\VOSDK and for the CompilerTests applications that "xSharp Tests30.viproj" marks as VO, Core otherwise.
    /// </summary>
    public static class BenchCorpus
    {
        private static readonly Lazy<string> s_repoRoot = new Lazy<string>(FindRepoRoot);
        private static readonly Lazy<IReadOnlyDictionary<string, string>> s_compilerTestDialects = new Lazy<IReadOnlyDictionary<string, string>>(LoadCompilerTestDialects);

        public static string RepoRoot => s_repoRoot.Value;

        public const string CompilerTestsPrefix = "src/CompilerTests/";

        private static string FindRepoRoot()
        {
            var dir = new DirectoryInfo(AppContext.BaseDirectory);
            while (dir != null)
            {
                if (Directory.Exists(Path.Combine(dir.FullName, "src", "Runtime")) &&
                    Directory.Exists(Path.Combine(dir.FullName, "src", "CompilerTests")))
                {
                    return dir.FullName;
                }
                dir = dir.Parent;
            }
            throw new InvalidOperationException("Cannot find the repository root starting from " + AppContext.BaseDirectory);
        }

        /// <summary>All corpus files as absolute paths, sorted.</summary>
        public static IReadOnlyList<string> Files()
        {
            var src = Path.Combine(RepoRoot, "src");
            var result = new List<string>();
            result.AddRange(Directory.EnumerateFiles(Path.Combine(src, "CompilerTests", "Applications"), "*.prg", SearchOption.AllDirectories));
            result.AddRange(Directory.EnumerateFiles(Path.Combine(src, "Runtime"), "*.prg", SearchOption.AllDirectories)
                .Where(f => !IsGeneratedOutput(f)));
            result.Sort(StringComparer.OrdinalIgnoreCase);
            return result;
        }

        private static bool IsGeneratedOutput(string path)
        {
            var segments = path.Split(Path.DirectorySeparatorChar, Path.AltDirectorySeparatorChar);
            return segments.Any(s => s.Equals("obj", StringComparison.OrdinalIgnoreCase) || s.Equals("bin", StringComparison.OrdinalIgnoreCase));
        }

        public static string ToRelative(string path)
        {
            var full = Path.GetFullPath(path);
            var root = RepoRoot.TrimEnd(Path.DirectorySeparatorChar) + Path.DirectorySeparatorChar;
            if (full.StartsWith(root, StringComparison.OrdinalIgnoreCase))
            {
                full = full.Substring(root.Length);
            }
            return full.Replace('\\', '/');
        }

        public static bool IsCompilerTestsFile(string path)
            => ToRelative(path).StartsWith(CompilerTestsPrefix, StringComparison.OrdinalIgnoreCase);

        public static XSharpDialect DialectFor(string path)
        {
            var rel = ToRelative(path);
            if (rel.StartsWith("src/Runtime/VOSDK/", StringComparison.OrdinalIgnoreCase))
            {
                return XSharpDialect.VO;
            }
            const string apps = "src/CompilerTests/Applications/";
            if (rel.StartsWith(apps, StringComparison.OrdinalIgnoreCase))
            {
                var rest = rel.Substring(apps.Length);
                var slash = rest.IndexOf('/');
                var app = slash > 0 ? rest.Substring(0, slash) : rest;
                if (s_compilerTestDialects.Value.TryGetValue(app, out var dialect) &&
                    string.Equals(dialect, "VO", StringComparison.OrdinalIgnoreCase))
                {
                    return XSharpDialect.VO;
                }
            }
            return XSharpDialect.Core;
        }

        // Built exactly as XsIdeAdapter.ParseOptionsFor builds them (XSharpSyntax.Ide is not referenced here): the specific
        // options' defaults (IncludePaths = the default include folder, NoStdDef off) with only the dialect set.
        private static readonly XSharpParseOptions s_core = XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { Dialect = XSharpDialect.Core });
        private static readonly XSharpParseOptions s_vo = XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { Dialect = XSharpDialect.VO });

        /// <summary>Parse options of the VO dialect (everything else default).</summary>
        public static XSharpParseOptions VoOptions => s_vo;

        /// <summary>
        /// Parse options for a corpus file (Core or VO dialect; everything else default, ParseLevel Complete): the same options
        /// as the IDE adapter and the differential runner (XsIdeAdapter.ParseOptionsFor).
        /// </summary>
        public static XSharpParseOptions OptionsFor(string path)
            => DialectFor(path) == XSharpDialect.VO ? s_vo : s_core;

        // "Application = C001" ... "Dialect = Core" ... "Folder = %ProjectPath%\Applications\C001\"
        private static IReadOnlyDictionary<string, string> LoadCompilerTestDialects()
        {
            var result = new Dictionary<string, string>(StringComparer.OrdinalIgnoreCase);
            var file = Path.Combine(RepoRoot, "src", "CompilerTests", "xSharp Tests30.viproj");
            if (!File.Exists(file))
            {
                return result;
            }
            string? dialect = null;
            foreach (var raw in File.ReadLines(file))
            {
                var line = raw.Trim();
                if (line.StartsWith("Application = ", StringComparison.Ordinal))
                {
                    dialect = null;
                }
                else if (line.StartsWith("Dialect = ", StringComparison.Ordinal))
                {
                    dialect = line.Substring("Dialect = ".Length).Trim();
                }
                else if (line.StartsWith("Folder = ", StringComparison.Ordinal) && dialect != null)
                {
                    var folder = line.Substring("Folder = ".Length).Trim().TrimEnd('\\', '/');
                    var name = folder.Substring(folder.LastIndexOfAny(new[] { '\\', '/' }) + 1);
                    result[name] = dialect;
                }
            }
            return result;
        }
    }
}
