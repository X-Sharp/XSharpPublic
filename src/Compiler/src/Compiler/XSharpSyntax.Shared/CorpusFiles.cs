//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text.RegularExpressions;

namespace XSharp.Syntax.Shared
{
    /// <summary>
    /// The .prg corpus of the parser tests and of the differential runner: src\CompilerTests\Applications\**\*.prg,
    /// src\Runtime\**\*.prg (Core, without bin/obj) and src\Runtime\VOSDK\**\*.prg (VO dialect). Compiled into
    /// XSharp.Syntax.Tests and XSharp.Syntax.Diff (linked file); it uses no parser types, the dialect is a name.
    /// </summary>
    internal static class CorpusFiles
    {
        /// <summary>The name of the Core dialect, as IdeOptions.Dialect and the XsParserBaseline list file take it.</summary>
        public const string Core = "Core";

        /// <summary>The name of the VO dialect.</summary>
        public const string VO = "VO";

        /// <summary>The name of the XBase++ dialect (the XSharpDialect name; a viproj says XBasePP, an xsproj XPP).</summary>
        public const string XPP = "XPP";

        /// <summary>The name of the Harbour dialect.</summary>
        public const string Harbour = "Harbour";

        /// <summary>The name of the FoxPro dialect.</summary>
        public const string FoxPro = "FoxPro";

        /// <summary>
        /// Corpus files for which the round trip is known to fail because of XSharpLexer behaviour (not because of
        /// the token adapter). Paths are relative to the repository root, with forward slashes.
        /// </summary>
        public static readonly IReadOnlyList<(string Path, string Reason)> KnownLexerGaps = new List<(string Path, string Reason)>
        {
        };

        private static readonly Lazy<string> s_repoRoot = new Lazy<string>(FindRepoRoot);
        private static readonly Lazy<IReadOnlyDictionary<string, string>> s_compilerTestDialects = new Lazy<IReadOnlyDictionary<string, string>>(LoadCompilerTestDialects);
        private static readonly Lazy<IReadOnlyDictionary<string, ProjectFlags>> s_compilerTestFlags = new Lazy<IReadOnlyDictionary<string, ProjectFlags>>(LoadCompilerTestFlags);

        public static string RepoRoot => s_repoRoot.Value;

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

        /// <summary>All corpus files as absolute paths, sorted (ordinal, ignoring case).</summary>
        public static IReadOnlyList<string> Files()
        {
            var src = Path.Combine(RepoRoot, "src");
            var result = new List<string>();
            result.AddRange(Directory.EnumerateFiles(Path.Combine(src, "CompilerTests", "Applications"), "*.prg", SearchOption.AllDirectories));
            result.AddRange(Directory.EnumerateFiles(Path.Combine(src, "Runtime"), "*.prg", SearchOption.AllDirectories)
                .Where(f => !IsGeneratedOutput(f)));
            // VOSDK files are part of src\Runtime, so they are included once, with the VO dialect (see DialectFor).
            result.Sort(StringComparer.OrdinalIgnoreCase);
            return result;
        }

        private static bool IsGeneratedOutput(string path)
        {
            var segments = path.Split(Path.DirectorySeparatorChar, Path.AltDirectorySeparatorChar);
            return segments.Any(s => s.Equals("obj", StringComparison.OrdinalIgnoreCase) || s.Equals("bin", StringComparison.OrdinalIgnoreCase));
        }

        /// <summary>The path relative to the repository root, with forward slashes (unchanged when outside the repository).</summary>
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

        public static string ToAbsolute(string relativeOrAbsolute)
        {
            return Path.IsPathRooted(relativeOrAbsolute) ? relativeOrAbsolute : Path.Combine(RepoRoot, relativeOrAbsolute);
        }

        public static string? KnownGapReason(string path)
        {
            var rel = ToRelative(ToAbsolute(path));
            foreach (var gap in KnownLexerGaps)
            {
                if (string.Equals(gap.Path, rel, StringComparison.OrdinalIgnoreCase))
                {
                    return gap.Reason;
                }
            }
            return null;
        }

        /// <summary>
        /// The dialect a corpus file is parsed with: <see cref="VO"/> for VOSDK and for the CompilerTests applications whose entry
        /// in "xSharp Tests30.viproj" says Dialect = VO; <see cref="XPP"/> when <see cref="ProjectDialectFor"/> is XBasePP or XPP,
        /// <see cref="Harbour"/> when it is Harbour and <see cref="FoxPro"/> when it is FoxPro (ignoring case); <see cref="Core"/>
        /// for everything else (Vulcan, XBaseNet, no project).
        /// </summary>
        public static string DialectFor(string path)
        {
            var rel = ToRelative(ToAbsolute(path));
            if (rel.StartsWith("src/Runtime/VOSDK/", StringComparison.OrdinalIgnoreCase))
            {
                return VO;
            }
            const string apps = "src/CompilerTests/Applications/";
            if (rel.StartsWith(apps, StringComparison.OrdinalIgnoreCase))
            {
                var rest = rel.Substring(apps.Length);
                var slash = rest.IndexOf('/');
                var app = slash > 0 ? rest.Substring(0, slash) : rest;
                if (s_compilerTestDialects.Value.TryGetValue(app, out var dialect) &&
                    string.Equals(dialect, VO, StringComparison.OrdinalIgnoreCase))
                {
                    return VO;
                }
            }
            var project = ProjectDialectFor(path);
            if (string.Equals(project, "XBasePP", StringComparison.OrdinalIgnoreCase) || string.Equals(project, XPP, StringComparison.OrdinalIgnoreCase))
            {
                return XPP;
            }
            if (string.Equals(project, Harbour, StringComparison.OrdinalIgnoreCase))
            {
                return Harbour;
            }
            if (string.Equals(project, FoxPro, StringComparison.OrdinalIgnoreCase))
            {
                return FoxPro;
            }
            return Core;
        }

        /// <summary>
        /// The parse option values of a corpus file, in the form XParseOptions.FromVsValues takes them (and the XsParserBaseline
        /// list passes them to the file's project): for a <see cref="FoxPro"/> file <c>dialect:FoxPro</c> followed by the
        /// options of its project that change parsing, each as <c>name+</c> / <c>name-</c> when the project sets it:
        /// <c>memvar</c> (MemVars: the <c>foxmemvardecl</c> statements and the memvar standard header), <c>allowdot</c> (the
        /// lexer's keyword check before a dot) and <c>nostddefs</c> (the standard header), then (src\Runtime projects only)
        /// <c>i:&lt;folder&gt;</c> for each folder of the project's <c>IncludePaths</c> (<see cref="IncludeFolders"/>), as VS passes
        /// them, so that a header found only there gives its UDC rules as in the IDE. Empty for every other file: the
        /// other dialects are parsed with the dialect only, as before (their baseline lines and adapter hashes stay unchanged).
        /// Defines (DEBUG, TRACE, NOASSERT) are not passed for any corpus file.
        /// <list type="bullet">
        /// <item>CompilerTests applications: the <c>MemVar</c>, <c>AllowDotOption</c> and <c>IgnoreStdDefs</c> lines of the app's
        /// General Options in "xSharp Tests30.viproj" (0 or 1).</item>
        /// <item>src\Runtime projects: the <c>MemVar</c>, <c>Allowdot</c> and <c>Nostandarddefs</c> elements of the project
        /// (true or false, ignoring case; the first of each).</item>
        /// </list>
        /// </summary>
        public static IReadOnlyList<string> OptionValuesFor(string path)
        {
            if (!string.Equals(DialectFor(path), FoxPro, StringComparison.Ordinal))
            {
                return Array.Empty<string>();
            }
            var flags = ProjectFlagsFor(path);
            var result = new List<string> { "dialect:" + FoxPro };
            void Add(string name, bool? value)
            {
                if (value.HasValue)
                {
                    result.Add(name + (value.Value ? "+" : "-"));
                }
            }
            Add("memvar", flags?.MemVar);
            Add("allowdot", flags?.AllowDot);
            Add("nostddefs", flags?.NoStdDefs);
            // the project's include folders, as VS passes them ("i:<folder>"): a file that includes a header of another
            // folder (XSharp.VFP.UI.Tests and VFPMenuSupport.xh) sees its rules as in the IDE
            if (flags != null)
            {
                foreach (var folder in flags.IncludePaths)
                {
                    result.Add("i:" + folder);
                }
            }
            return result;
        }

        /// <summary>The parse-relevant options of the project of a corpus file (<see cref="OptionValuesFor"/>); null when there is none.</summary>
        private static ProjectFlags? ProjectFlagsFor(string path)
        {
            var rel = ToRelative(ToAbsolute(path));
            const string apps = "src/CompilerTests/Applications/";
            if (rel.StartsWith(apps, StringComparison.OrdinalIgnoreCase))
            {
                var rest = rel.Substring(apps.Length);
                var slash = rest.IndexOf('/');
                var app = slash > 0 ? rest.Substring(0, slash) : rest;
                return s_compilerTestFlags.Value.TryGetValue(app, out var flags) ? flags : null;
            }
            if (!rel.StartsWith("src/Runtime/", StringComparison.OrdinalIgnoreCase))
            {
                return null;
            }
            return ProjectUnder(ToAbsolute(path), Path.Combine(RepoRoot, "src", "Runtime"))?.Flags;
        }

        /// <summary>The project options of <see cref="OptionValuesFor"/>; null: the project does not set the option.</summary>
        private sealed class ProjectFlags
        {
            public bool? MemVar;
            public bool? AllowDot;
            public bool? NoStdDefs;

            /// <summary>The existing folders of the project's first <c>IncludePaths</c> element (src\Runtime projects only).</summary>
            public List<string> IncludePaths = new List<string>();
        }

        /// <summary>
        /// The <c>Dialect</c> of the project a corpus file belongs to, as the project file spells it (<c>Core</c>, <c>VO</c>,
        /// <c>Vulcan</c>, <c>XBaseNet</c>, <c>FoxPro</c>, <c>XBasePP</c> in a viproj, <c>XPP</c> in an xsproj, <c>Harbour</c>), or
        /// null when the file is in no project. <see cref="DialectFor"/> stays the dialect the file is parsed with.
        /// <list type="bullet">
        /// <item>src\CompilerTests\Applications\&lt;app&gt;\...: the <c>Dialect</c> of the app's entry in "xSharp Tests30.viproj"
        /// (the entry whose <c>Folder</c> is the app folder); null when there is none.</item>
        /// <item>src\Runtime\...: the nearest folder above the file that holds an *.xsproj decides. Its project is the first
        /// file of that folder (ordinal, ignoring case) that is not a ".Next" twin, else the first one. The file belongs to the
        /// project when a <c>&lt;Compile Include="..."&gt;</c> of the project names it (resolved against the project folder,
        /// ignoring case; wildcard and property includes list nothing), else it is in no project: the FoxProClassMembers script
        /// lies in the XSharp.VFP.UI folder, but the project does not compile it. An SDK-style project (<c>Sdk</c> on the
        /// <c>Project</c> or an <c>Import</c> element, or an <c>Sdk</c> element) also owns, as the SDK default compile items do,
        /// every *.prg below its folder except bin\ and obj\ and the <c>&lt;Compile Remove="..."&gt;</c> globs (property removes
        /// list nothing), unless <c>EnableDefaultCompileItems</c> or <c>EnableDefaultItems</c> is false. The dialect is the
        /// first <c>&lt;Dialect&gt;</c> element of that project; null when it has none.</item>
        /// <item>everything else: null.</item>
        /// </list>
        /// </summary>
        public static string? ProjectDialectFor(string path)
        {
            var rel = ToRelative(ToAbsolute(path));
            const string apps = "src/CompilerTests/Applications/";
            if (rel.StartsWith(apps, StringComparison.OrdinalIgnoreCase))
            {
                var rest = rel.Substring(apps.Length);
                var slash = rest.IndexOf('/');
                var app = slash > 0 ? rest.Substring(0, slash) : rest;
                return s_compilerTestDialects.Value.TryGetValue(app, out var dialect) ? dialect : null;
            }
            if (!rel.StartsWith("src/Runtime/", StringComparison.OrdinalIgnoreCase))
            {
                return null;
            }
            return ProjectDialectUnder(ToAbsolute(path), Path.Combine(RepoRoot, "src", "Runtime"));
        }

        /// <summary>
        /// The project dialect of <paramref name="path"/> by the nearest folder below <paramref name="top"/> that holds an
        /// *.xsproj (the src\Runtime rule of <see cref="ProjectDialectFor"/>); null when the file is in no project.
        /// </summary>
        internal static string? ProjectDialectUnder(string path, string top)
            => ProjectUnder(path, top)?.Dialect;

        /// <summary>The project that owns <paramref name="path"/> by the rule of <see cref="ProjectDialectUnder"/>; null when none does.</summary>
        private static RuntimeProject? ProjectUnder(string path, string top)
        {
            var file = Path.GetFullPath(path);
            var runtime = Path.GetFullPath(top).TrimEnd(Path.DirectorySeparatorChar, Path.AltDirectorySeparatorChar);
            var dir = Path.GetDirectoryName(file);
            while (dir != null && dir.Length > runtime.Length && dir.StartsWith(runtime, StringComparison.OrdinalIgnoreCase))
            {
                var project = s_runtimeProjects.GetOrAdd(dir, LoadRuntimeProject);
                if (project != null)
                {
                    return project.Owns(file) ? project : null;
                }
                dir = Path.GetDirectoryName(dir);
            }
            return null;
        }

        private sealed class RuntimeProject
        {
            public string? Dialect;
            public ProjectFlags Flags = new ProjectFlags();
            public HashSet<string> Files = new HashSet<string>(StringComparer.OrdinalIgnoreCase);

            /// <summary>The project folder when the project uses the SDK default compile items, else null.</summary>
            public string? DefaultItemsFolder;

            /// <summary>The <c>&lt;Compile Remove&gt;</c> globs of an SDK-style project, relative to its folder ('/' separated).</summary>
            public List<Regex> Removes = new List<Regex>();

            public bool Owns(string file)
            {
                if (Files.Contains(file))
                {
                    return true;
                }
                if (DefaultItemsFolder == null || !string.Equals(Path.GetExtension(file), ".prg", StringComparison.OrdinalIgnoreCase))
                {
                    return false;
                }
                var rel = file.Substring(DefaultItemsFolder.Length + 1).Replace('\\', '/');
                // DefaultItemExcludes: the output and intermediate folders of the project
                if (rel.StartsWith("bin/", StringComparison.OrdinalIgnoreCase) || rel.StartsWith("obj/", StringComparison.OrdinalIgnoreCase))
                {
                    return false;
                }
                return !Removes.Any(r => r.IsMatch(rel));
            }
        }

        private static readonly ConcurrentDictionary<string, RuntimeProject?> s_runtimeProjects =
            new ConcurrentDictionary<string, RuntimeProject?>(StringComparer.OrdinalIgnoreCase);

        private static readonly Regex s_compileInclude = new Regex(
            "<Compile\\s+Include\\s*=\\s*\"([^\"]+)\"", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        private static readonly Regex s_compileRemove = new Regex(
            "<Compile\\s+Remove\\s*=\\s*\"([^\"]+)\"", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        // <Project Sdk="...">, <Import ... Sdk="..." /> or <Sdk Name="..." />
        private static readonly Regex s_sdkProject = new Regex(
            "<(Project|Import)\\b[^>]*\\bSdk\\s*=|<Sdk\\s+Name\\s*=", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        private static readonly Regex s_defaultItemsOff = new Regex(
            "<(EnableDefaultCompileItems|EnableDefaultItems)>\\s*false\\s*</", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>An MSBuild item glob relative to the project folder ('/' separated) as an anchored regex.</summary>
        private static Regex GlobToRegex(string glob)
        {
            var g = glob.Replace('\\', '/').TrimStart('/');
            var sb = new System.Text.StringBuilder("^");
            for (var i = 0; i < g.Length; i++)
            {
                var c = g[i];
                if (c == '*' && i + 1 < g.Length && g[i + 1] == '*')
                {
                    if (i + 2 < g.Length && g[i + 2] == '/')
                    {
                        sb.Append("(.*/)?");
                        i += 2;
                    }
                    else
                    {
                        sb.Append(".*");
                        i += 1;
                    }
                }
                else if (c == '*')
                {
                    sb.Append("[^/]*");
                }
                else if (c == '?')
                {
                    sb.Append("[^/]");
                }
                else
                {
                    sb.Append(Regex.Escape(c.ToString()));
                }
            }
            sb.Append('$');
            return new Regex(sb.ToString(), RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        }

        private static readonly Regex s_dialectElement = new Regex(
            "<Dialect>\\s*([^<\\s][^<]*?)\\s*</Dialect>", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>The project of a folder (see <see cref="ProjectDialectFor"/>), or null when the folder holds no *.xsproj.</summary>
        private static RuntimeProject? LoadRuntimeProject(string dir)
        {
            var projects = Directory.GetFiles(dir, "*.xsproj").OrderBy(p => p, StringComparer.OrdinalIgnoreCase).ToList();
            if (projects.Count == 0)
            {
                return null;
            }
            var chosen = projects.FirstOrDefault(p => Path.GetFileName(p).IndexOf(".Next.", StringComparison.OrdinalIgnoreCase) < 0) ?? projects[0];
            var text = File.ReadAllText(chosen);
            var project = new RuntimeProject();
            // the first of each element: the project itself, then the files it imports
            var settings = text + ImportedText(text, dir);
            var dialect = s_dialectElement.Match(settings);
            if (dialect.Success)
            {
                project.Dialect = dialect.Groups[1].Value;
            }
            project.Flags.MemVar = BoolElement(settings, "MemVar");
            project.Flags.AllowDot = BoolElement(settings, "Allowdot");
            project.Flags.NoStdDefs = BoolElement(settings, "Nostandarddefs");
            project.Flags.IncludePaths = IncludeFolders(text, dir);
            foreach (Match m in s_compileInclude.Matches(text))
            {
                var include = m.Groups[1].Value.Replace('\\', Path.DirectorySeparatorChar);
                if (include.IndexOfAny(new[] { '*', '?', '$' }) >= 0)
                {
                    continue;
                }
                try
                {
                    project.Files.Add(Path.GetFullPath(Path.Combine(dir, include)));
                }
                catch (ArgumentException)
                {
                    // an include that is not a path lists nothing
                }
            }
            if (s_sdkProject.IsMatch(text) && !s_defaultItemsOff.IsMatch(text))
            {
                project.DefaultItemsFolder = Path.GetFullPath(dir).TrimEnd(Path.DirectorySeparatorChar, Path.AltDirectorySeparatorChar);
                foreach (Match m in s_compileRemove.Matches(text))
                {
                    foreach (var item in m.Groups[1].Value.Split(';'))
                    {
                        var glob = item.Trim();
                        // a property remove lists nothing
                        if (glob.Length > 0 && glob.IndexOf('$') < 0)
                        {
                            project.Removes.Add(GlobToRegex(glob));
                        }
                    }
                }
            }
            return project;
        }

        private static readonly Regex s_import = new Regex(
            "<Import\\s+Project\\s*=\\s*\"([^\"$*?]+)\"\\s*/>", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// The text of the files a project in <paramref name="dir"/> imports itself by a relative path (TestSupport\FoxCompatibility.props
        /// holds the dialect of the FoxPro test projects); an import with a property, or inside an imported file, is left out.
        /// </summary>
        private static string ImportedText(string text, string dir)
        {
            var sb = new System.Text.StringBuilder();
            foreach (Match m in s_import.Matches(text))
            {
                var file = Path.Combine(dir, m.Groups[1].Value.Replace('\\', Path.DirectorySeparatorChar));
                if (File.Exists(file))
                {
                    sb.Append('\n').Append(File.ReadAllText(file));
                }
            }
            return sb.ToString();
        }

        /// <summary>
        /// The folders of the first <c>&lt;IncludePaths&gt;</c> element of a project in <paramref name="dir"/>, ';'-separated,
        /// with <c>$(ProjectDir)</c> and <c>$(MsBuildProjectDirectory)</c> (ignoring case) resolved to the project folder; a value with
        /// another property (<c>$(IncludePaths)</c>, <c>$(CommonInclude)</c>) is left out, as ExternalCorpus does; only folders that
        /// exist, as full paths, each once.
        /// </summary>
        private static List<string> IncludeFolders(string text, string dir)
        {
            var result = new List<string>();
            var m = Regex.Match(text, "<IncludePaths>\\s*([^<]*?)\\s*</IncludePaths>", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
            if (!m.Success)
            {
                return result;
            }
            var folder = Path.GetFullPath(dir).TrimEnd(Path.DirectorySeparatorChar, Path.AltDirectorySeparatorChar);
            foreach (var item in m.Groups[1].Value.Split(';'))
            {
                var value = Regex.Replace(item.Trim(), "\\$\\((ProjectDir|MsBuildProjectDirectory)\\)", match =>
                    match.Groups[1].Value.Equals("ProjectDir", StringComparison.OrdinalIgnoreCase) ? folder + Path.DirectorySeparatorChar : folder,
                    RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
                if (value.Length == 0 || value.Contains("$("))
                {
                    continue;
                }
                try
                {
                    var full = Path.GetFullPath(Path.Combine(folder, value.Replace('\\', Path.DirectorySeparatorChar)))
                        .TrimEnd(Path.DirectorySeparatorChar, Path.AltDirectorySeparatorChar);
                    if (Directory.Exists(full) && !result.Contains(full, StringComparer.OrdinalIgnoreCase))
                    {
                        result.Add(full);
                    }
                }
                catch (ArgumentException)
                {
                    // a value that is not a path names no folder
                }
            }
            return result;
        }

        /// <summary>The first <c>&lt;name&gt;true|false&lt;/name&gt;</c> element of a project (ignoring case); null when there is none.</summary>
        private static bool? BoolElement(string text, string name)
        {
            var m = Regex.Match(text, "<" + name + ">\\s*(true|false)\\s*</" + name + ">", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
            return m.Success ? string.Equals(m.Groups[1].Value, "true", StringComparison.OrdinalIgnoreCase) : (bool?)null;
        }

        // "Folder = %ProjectPath%\Applications\C001\" ... "[C001 General Options]" ... "MemVar=1" ... "ENDApplication = C001"
        private static IReadOnlyDictionary<string, ProjectFlags> LoadCompilerTestFlags()
        {
            var result = new Dictionary<string, ProjectFlags>(StringComparer.OrdinalIgnoreCase);
            var file = Path.Combine(RepoRoot, "src", "CompilerTests", "xSharp Tests30.viproj");
            if (!File.Exists(file))
            {
                return result;
            }
            ProjectFlags? flags = null;
            foreach (var raw in File.ReadLines(file))
            {
                var line = raw.Trim();
                if (line.StartsWith("Application = ", StringComparison.Ordinal) || line.StartsWith("ENDApplication", StringComparison.Ordinal))
                {
                    flags = null;
                }
                else if (line.StartsWith("Folder = ", StringComparison.Ordinal))
                {
                    var folder = line.Substring("Folder = ".Length).Trim().TrimEnd('\\', '/');
                    var name = folder.Substring(folder.LastIndexOfAny(new[] { '\\', '/' }) + 1);
                    flags = new ProjectFlags();
                    result[name] = flags;
                }
                else if (flags != null)
                {
                    if (line.StartsWith("MemVar=", StringComparison.Ordinal))
                    {
                        flags.MemVar = line.EndsWith("=1", StringComparison.Ordinal);
                    }
                    else if (line.StartsWith("AllowDotOption=", StringComparison.Ordinal))
                    {
                        flags.AllowDot = line.EndsWith("=1", StringComparison.Ordinal);
                    }
                    else if (line.StartsWith("IgnoreStdDefs=", StringComparison.Ordinal))
                    {
                        flags.NoStdDefs = line.EndsWith("=1", StringComparison.Ordinal);
                    }
                }
            }
            return result;
        }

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
