//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text.RegularExpressions;

namespace XSharp.Syntax.Shared
{
    /// <summary>
    /// A corpus outside the repository (the external VO code bases): the .prg files the *.xsproj
    /// projects under a folder compile, each with its project's parse options as the VS code model passes them
    /// (XParseOptions.FromVsValues: "dialect:", "nostddefs+", "d:", "i:"). Compiled into XSharp.Syntax.Diff and XSharp.Syntax.Tests
    /// (linked file). Folders named bin, obj, .git, .vs and .claude (worktree copies) are skipped; a file two projects compile
    /// belongs to the first (ordinal path order).
    /// </summary>
    internal static class ExternalCorpus
    {
        private static readonly string[] s_skippedFolders = { "bin", "obj", ".git", ".vs", ".claude" };

        private static readonly Regex s_compileInclude = new Regex(
            "<Compile\\s+Include\\s*=\\s*\"([^\"]+)\"", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>Every .prg file the projects under <paramref name="root"/> compile, sorted by path (ordinal, ignoring case).</summary>
        public static IReadOnlyList<(string Path, string Dialect, IReadOnlyList<string> Options)> Files(string root)
        {
            var result = new Dictionary<string, (string Path, string Dialect, IReadOnlyList<string> Options)>(StringComparer.OrdinalIgnoreCase);
            foreach (var project in Projects(Path.GetFullPath(root)).OrderBy(p => p, StringComparer.OrdinalIgnoreCase))
            {
                var text = File.ReadAllText(project);
                var options = OptionsOf(project, text);
                var dialect = Element(text, "Dialect") ?? "Core";
                var folder = Path.GetDirectoryName(project)!;
                foreach (Match m in s_compileInclude.Matches(text))
                {
                    var include = m.Groups[1].Value;
                    if (include.IndexOfAny(new[] { '*', '?' }) >= 0 || include.Contains("$(") ||
                        !include.EndsWith(".prg", StringComparison.OrdinalIgnoreCase))
                    {
                        continue;
                    }
                    var file = Path.GetFullPath(Path.Combine(folder, include));
                    if (File.Exists(file) && !result.ContainsKey(file))
                    {
                        result[file] = (file, dialect, options);
                    }
                }
            }
            return result.Values.OrderBy(f => f.Path, StringComparer.OrdinalIgnoreCase).ToList();
        }

        /// <summary>The parse option values of one project (the first element of each property, MSBuild properties left out).</summary>
        public static IReadOnlyList<string> ProjectOptions(string project) => OptionsOf(Path.GetFullPath(project), File.ReadAllText(project));

        private static IReadOnlyList<string> OptionsOf(string project, string text)
        {
            var options = new List<string> { "dialect:" + (Element(text, "Dialect") ?? "Core") };
            if (string.Equals(Element(text, "NoStandardDefs"), "true", StringComparison.OrdinalIgnoreCase))
            {
                options.Add("nostddefs+");
            }
            // fixture corpus: a FoxPro project's MemVar option changes parsing (foxmemvardecl, the memvar standard header);
            // the other dialects keep the options they always had
            if (string.Equals(Element(text, "Dialect"), "FoxPro", StringComparison.OrdinalIgnoreCase) &&
                string.Equals(Element(text, "MemVar"), "true", StringComparison.OrdinalIgnoreCase))
            {
                options.Add("memvar+");
            }
            var defines = Values(Element(text, "DefineConstants"));
            if (defines.Count > 0)
            {
                options.Add("d:" + string.Join(";", defines));
            }
            var folder = Path.GetDirectoryName(project)!;
            foreach (var include in Values(Element(text, "IncludePaths")))
            {
                options.Add("i:" + Path.GetFullPath(Path.Combine(folder, include)));
            }
            return options;
        }

        /// <summary>The ';'-separated values of a property, without MSBuild property references ($(...)).</summary>
        private static List<string> Values(string? value)
        {
            return (value ?? "").Split(new[] { ';' }, StringSplitOptions.RemoveEmptyEntries)
                .Select(v => v.Trim())
                .Where(v => v.Length > 0 && !v.Contains("$("))
                .ToList();
        }

        private static string? Element(string text, string name)
        {
            var m = Regex.Match(text, "<" + name + ">\\s*([^<]*?)\\s*</" + name + ">", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
            return m.Success && m.Groups[1].Value.Length > 0 ? m.Groups[1].Value : null;
        }

        private static IEnumerable<string> Projects(string folder)
        {
            var pending = new Stack<string>();
            pending.Push(folder);
            while (pending.Count > 0)
            {
                var dir = pending.Pop();
                foreach (var project in Directory.EnumerateFiles(dir, "*.xsproj"))
                {
                    yield return project;
                }
                foreach (var sub in Directory.EnumerateDirectories(dir))
                {
                    if (!s_skippedFolders.Contains(Path.GetFileName(sub), StringComparer.OrdinalIgnoreCase))
                    {
                        pending.Push(sub);
                    }
                }
            }
        }
    }
}
