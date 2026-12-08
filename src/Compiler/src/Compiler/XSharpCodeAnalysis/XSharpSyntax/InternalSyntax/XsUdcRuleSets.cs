//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.Runtime.ExceptionServices;
using System.Text;
using System.Threading;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// The UDC rule sets of the IDE, built by the shared preprocessor in <see cref="PPMode.RulesOnly"/> and cached
    /// across documents and threads: a header layer per
    /// <see cref="HeaderKey"/> and a file layer per header key, path and directive texts.
    /// </summary>
    /// <remarks>
    /// <para>
    /// Header layer: a rules-only run over an empty text whose file is the document (so the standard header resolves through the
    /// document's folder and the include paths as on the old path). File layer: a rules-only run over a synthetic source made of
    /// the directive texts joined with CRLF (one directive per ordinal), the document as its file (its folder resolves
    /// <c>#include</c>), started from the header layer's end state; it records per synthetic line its ordinal and the define
    /// history (PPMode.RulesOnly's DefineObserver). A file without directives, or with only directives that cannot change the rules
    /// or the defines (<see cref="NeedsFileLayer"/>), gets the header layer.
    /// </para>
    /// <para>
    /// One build per key (<see cref="Lazy{T}"/> with <see cref="LazyThreadSafetyMode.ExecutionAndPublication"/>). An exception of a
    /// build reaches the caller and leaves no entry behind; it is latched for its key (the failure latch). An entry whose
    /// included files changed (write time or length, checked at most every 2 s per entry) is dropped; a file layer whose header layer is no longer the cached one too. The tables are bound
    /// (<see cref="MaxFileEntries"/>, <see cref="MaxHeaderEntries"/>) and cleared when full.
    /// </para>
    /// <para>
    /// Nested includes: every include a build looks for is recorded with the file that holds the #include (a probe, found or
    /// not). The header key ends with how the probes of its base key resolve from the document's folder, so a folder-local
    /// <c>CustomDefs.xh</c> gives its folder a layer of its own while folders that resolve every name alike share one; a file layer
    /// is dropped when one of its probes resolves differently. A file that appears, goes or changes is noticed within
    /// <see cref="CheckIntervalMs"/> (the resolutions are cached that long).
    /// </para>
    /// </remarks>
    internal static class XsUdcRuleSets
    {
        internal const int MaxFileEntries = 512;
        internal const int MaxHeaderEntries = 32;

        /// <summary>How often (milliseconds) an entry's included files are checked at most.</summary>
        internal const long CheckIntervalMs = 2000;

        /// <summary>Tests: the clock in milliseconds (default: Stopwatch). Thread-static, so parallel tests do not see each other's hook.</summary>
        [ThreadStatic]
        internal static Func<long>? ClockForTests;

        /// <summary>The clock of the include checks in milliseconds (also <see cref="XsHeaderCache"/>'s).</summary>
        internal static long NowMs => ClockForTests?.Invoke() ?? (long)(Stopwatch.GetTimestamp() * (1000.0 / Stopwatch.Frequency));

        private sealed class Entry
        {
            internal Entry(Func<XsUdcRuleSet> build)
            {
                Lazy = new Lazy<XsUdcRuleSet>(() =>
                {
                    var set = build();
                    Interlocked.Exchange(ref CheckedAt, NowMs);
                    return set;
                }, LazyThreadSafetyMode.ExecutionAndPublication);
            }

            internal readonly Lazy<XsUdcRuleSet> Lazy;

            /// <summary>When the included files were checked last (or the set was built), <see cref="NowMs"/>.</summary>
            internal long CheckedAt;
        }

        private static readonly ConcurrentDictionary<string, Entry> s_headers = new ConcurrentDictionary<string, Entry>(StringComparer.Ordinal);
        private static readonly ConcurrentDictionary<FileKey, Entry> s_files = new ConcurrentDictionary<FileKey, Entry>();

        /// <summary>
        /// The failure latch: the first exception of a build per header key (string) or file key
        /// (<see cref="FileKey"/>); <see cref="GetOrBuild(CSharpParseOptions, string?, IReadOnlyList{XsUdcDirective}, out bool, out bool, XsLexerKind)"/>
        /// rethrows it without building again for <see cref="CheckIntervalMs"/> (then the next request builds again, so a fixed
        /// include is picked up; a build that still fails is latched again). Cleared by <see cref="Clear"/> and whenever a table is
        /// cleared because it is full.
        /// </summary>
        private static readonly ConcurrentDictionary<object, Failure> s_failures = new ConcurrentDictionary<object, Failure>();

        /// <summary>The keys whose failure was traced (once per key, as before the latch expired).</summary>
        private static readonly ConcurrentDictionary<object, byte> s_failuresTraced = new ConcurrentDictionary<object, byte>();

        /// <summary>A latched build failure and when it was latched (<see cref="NowMs"/>).</summary>
        private sealed class Failure
        {
            internal Failure(Exception exception, long at)
            {
                Exception = exception;
                At = at;
            }

            internal readonly Exception Exception;
            internal readonly long At;
        }

        /// <summary>
        /// Tests: called with <c>"header"</c> or <c>"file"</c> and the document path before a build of that layer; an exception it
        /// returns is thrown as the build's.
        /// </summary>
        internal static Func<string, string, Exception?>? BuildFaultForTests;

        private static int s_tableClears;

        /// <summary>Diagnostics: how often a full table (header or file layers) was cleared, process wide.</summary>
        internal static int TableClears => Volatile.Read(ref s_tableClears);

        private static int s_fileLayersBuilt;
        private static long s_buildTicks;

        /// <summary>Diagnostics: the file layers built so far, process wide (the skim check reports the run's difference).</summary>
        internal static int FileLayersBuilt => Volatile.Read(ref s_fileLayersBuilt);

        /// <summary>Diagnostics: the milliseconds the header and file layer builds took so far, process wide.</summary>
        internal static double BuildMilliseconds => Volatile.Read(ref s_buildTicks) * 1000.0 / Stopwatch.Frequency;

        private static int s_headerLayersBuilt;
        private static long s_headerBuildTicks;

        /// <summary>Diagnostics: the header layers built so far, process wide.</summary>
        internal static int HeaderLayersBuilt => Volatile.Read(ref s_headerLayersBuilt);

        /// <summary>Diagnostics: the part of <see cref="BuildMilliseconds"/> the header layer builds took.</summary>
        internal static double HeaderBuildMilliseconds => Volatile.Read(ref s_headerBuildTicks) * 1000.0 / Stopwatch.Frequency;

        private static long s_buildJitTicks;

        /// <summary>
        /// Diagnostics: the part of <see cref="BuildMilliseconds"/> the building threads spent in the JIT compiler (the first
        /// builds of a process compile the preprocessor and the lexer they run); 0 on a runtime without the counter.
        /// </summary>
        internal static double BuildJitMilliseconds => Volatile.Read(ref s_buildJitTicks) / (double)TimeSpan.TicksPerMillisecond;

        /// <summary>The JIT time of the current thread so far, in <see cref="TimeSpan"/> ticks; 0 on a runtime without the counter.</summary>
        private static long JitTicks()
        {
#if NET6_0_OR_GREATER
            return System.Runtime.JitInfo.GetCompilationTime(currentThread: true).Ticks;
#else
            return 0;
#endif
        }

        /// <summary>Tests: empties both tables and the failure latch.</summary>
        internal static void Clear()
        {
            s_headers.Clear();
            s_files.Clear();
            s_failures.Clear();
            s_failuresTraced.Clear();
            s_resolved.Clear();
            s_stats.Clear();
            s_headerProbes.Clear();
        }

        // ---------------------------------------------------------------------------------------------------------
        // Keys
        // ---------------------------------------------------------------------------------------------------------

        /// <summary>
        /// The key of the header layer of the document <paramref name="path"/> with the options <paramref name="o"/>, its parts joined
        /// with TAB: the resolved standard header (full path, last write time and length of the <c>XSharpDefs.xh</c> - or
        /// <c>StdDefs</c> - found as the old path finds it through the document's folder and the include paths; <c>embedded</c>;
        /// <c>none</c> without a standard header), dialect, <c>NoStdDef</c>, <c>StdDefs</c>, <c>IncludePaths</c>, the sorted
        /// <c>PreprocessorSymbols</c>, <c>VOPreprocessorBehaviour</c>, <c>ArrayZero</c> and the value of each option macro
        /// (<c>__VO1__</c> ... <c>__UNDECLARED__</c>); then, for every include name a header build with these parts tried (the nested
        /// headers of the standard header, e.g. <c>CustomDefs.xh</c>), the file it resolves to from the document's folder, or a miss
        /// (<see cref="ProbeSignature"/>). Folders that resolve every name alike share one header layer; a nested header that
        /// appears, goes or changes in a folder gives that folder another key (noticed within <see cref="CheckIntervalMs"/>).
        /// </summary>
        internal static string HeaderKey(CSharpParseOptions o, string? path)
        {
            var baseKey = BaseKey(o, path);
            return baseKey + "\t" + ProbeSignature(o, path, s_headerProbes.TryGetValue(baseKey, out var probes) ? probes : Array.Empty<Probe>());
        }

        /// <summary>One include a rules-only build tried: the name of its #include and the file that held the #include (null for the standard header).</summary>
        internal readonly struct Probe : IEquatable<Probe>
        {
            internal Probe(string name, string? includer)
            {
                Name = name;
                Includer = includer;
            }

            internal string Name { get; }
            internal string? Includer { get; }

            public bool Equals(Probe other)
                => string.Equals(Name, other.Name, StringComparison.OrdinalIgnoreCase) && string.Equals(Includer, other.Includer, StringComparison.OrdinalIgnoreCase);

            public override bool Equals(object? obj) => obj is Probe other && Equals(other);

            public override int GetHashCode() => StringComparer.OrdinalIgnoreCase.GetHashCode(Name);
        }

        /// <summary>
        /// Per header base key (<see cref="BaseKey"/>) the includes its header builds tried, the union over all builds in the order first
        /// seen (only grows; replaced as a whole).
        /// </summary>
        private static readonly ConcurrentDictionary<string, Probe[]> s_headerProbes = new ConcurrentDictionary<string, Probe[]>(StringComparer.Ordinal);

        /// <summary>The resolution of each probe from the folder of <paramref name="path"/>, joined with TAB.</summary>
        internal static string ProbeSignature(CSharpParseOptions o, string? path, IReadOnlyList<Probe> probes)
        {
            var sb = new StringBuilder();
            foreach (var probe in probes)
            {
                sb.Append(Resolve(o, path, probe.Name, probe.Includer)).Append('\t');
            }
            return sb.ToString();
        }

        /// <summary>Adds the probes of a header build to the union of its base key; true when the union grew.</summary>
        private static bool RegisterHeaderProbes(string baseKey, IReadOnlyList<Probe> probes)
        {
            while (true)
            {
                var known = s_headerProbes.TryGetValue(baseKey, out var old) ? old : null;
                var union = new List<Probe>(known ?? Array.Empty<Probe>());
                foreach (var probe in probes)
                {
                    if (!union.Contains(probe))
                    {
                        union.Add(probe);
                    }
                }
                if (known != null && union.Count == known.Length)
                {
                    return false;
                }
                if (known == null ? s_headerProbes.TryAdd(baseKey, union.ToArray()) : s_headerProbes.TryUpdate(baseKey, union.ToArray(), known))
                {
                    return true;
                }
            }
        }

        /// <summary>The key parts of <see cref="HeaderKey"/> without the probes of the nested headers.</summary>
        private static string BaseKey(CSharpParseOptions o, string? path)
        {
            var sb = new StringBuilder(256);
            sb.Append(ResolvedHeader(o, path)).Append('\t');
            sb.Append(o.Dialect).Append('\t');
            sb.Append(o.NoStdDef).Append('\t');
            sb.Append(o.StdDefs).Append('\t');
            sb.Append(string.Join(";", o.IncludePaths)).Append('\t');
            var symbols = new List<string>(o.PreprocessorSymbolNames);
            symbols.Sort(StringComparer.Ordinal);
            sb.Append(string.Join(";", symbols)).Append('\t');
            sb.Append(o.VOPreprocessorBehaviour).Append('\t');
            sb.Append(o.ArrayZero);
            foreach (var option in XSharpPreprocessor.OptionMacros)
            {
                sb.Append('\t').Append(o.HasOption(option.Replace("_", ""), null!, null!) ? '1' : '0');
            }
            return sb.ToString();
        }

        private sealed class Resolved
        {
            internal Resolved(string value, long checkedAt)
            {
                Value = value;
                CheckedAt = checkedAt;
            }

            internal readonly string Value;
            internal readonly long CheckedAt;
        }

        /// <summary>
        /// The resolved includes per folder, include name, including file and include paths, resolved again after
        /// <see cref="CheckIntervalMs"/>.
        /// </summary>
        private static readonly ConcurrentDictionary<string, Resolved> s_resolved = new ConcurrentDictionary<string, Resolved>(StringComparer.OrdinalIgnoreCase);

        private const int MaxResolvedEntries = 4096;

        private static string ResolvedHeader(CSharpParseOptions o, string? path)
        {
            if (o.NoStdDef && string.IsNullOrEmpty(o.StdDefs))
            {
                return "none";
            }
            var name = string.IsNullOrWhiteSpace(o.StdDefs) ? global::XSharp.Constants.StandardHeaderFile : o.StdDefs;
            return Resolve(o, path, name, null);
        }

        /// <summary>
        /// The file the #include <paramref name="name"/> in <paramref name="includer"/> (null: the standard header) of the document
        /// <paramref name="path"/> resolves to, from a cache entry younger than <see cref="CheckIntervalMs"/>: <c>full path|write
        /// ticks|length</c>, <c>embedded:&lt;base name&gt;</c> or <c>missing:&lt;name&gt;</c>.
        /// </summary>
        internal static string Resolve(CSharpParseOptions o, string? path, string name, string? includer)
        {
            var fileName = XsTokenAdapter.PreprocessorFileName(path);
            string folder;
            try
            {
                folder = Path.GetDirectoryName(fileName) ?? "";
            }
            catch (Exception)
            {
                folder = "";
            }
            var key = folder + "\t" + name + "\t" + includer + "\t" + string.Join(";", o.IncludePaths);
            long now = NowMs;
            if (s_resolved.TryGetValue(key, out var known) && now - known.CheckedAt < CheckIntervalMs)
            {
                return known.Value;
            }
            var value = ResolveInclude(o, fileName, name, includer);
            if (s_resolved.Count >= MaxResolvedEntries)
            {
                s_resolved.Clear();
            }
            s_resolved[key] = new Resolved(value, now);
            return value;
        }

        /// <summary>One file query (<see cref="Stat"/>): whether the path is a file, its last write time (UTC) and length, when it was made.</summary>
        private sealed class FileStat
        {
            internal FileStat(bool exists, DateTime written, long length, long checkedAt)
            {
                Exists = exists;
                Written = written;
                Length = length;
                CheckedAt = checkedAt;
            }

            internal readonly bool Exists;
            internal readonly DateTime Written;
            internal readonly long Length;
            internal readonly long CheckedAt;
        }

        /// <summary>
        /// The file queries of <see cref="IncludesOf"/> per path, made again after <see cref="CheckIntervalMs"/>: the builds of all files
        /// record the same include files. Not used to resolve an include: a folder new to <see cref="s_resolved"/> must see the
        /// files as they are now, or a result built from the current files could be published under an older resolution.
        /// </summary>
        private static readonly ConcurrentDictionary<string, FileStat> s_stats = new ConcurrentDictionary<string, FileStat>(StringComparer.OrdinalIgnoreCase);

        /// <summary>
        /// The file at <paramref name="path"/> as a <see cref="FileInfo"/> sees it, from a query younger than <see cref="CheckIntervalMs"/>;
        /// throws as the <see cref="FileInfo"/> constructor does for an invalid path.
        /// </summary>
        private static FileStat Stat(string path)
        {
            long now = NowMs;
            // a query from the future comes from a test clock of another thread (the table is process wide): made again
            if (s_stats.TryGetValue(path, out var known) && now >= known.CheckedAt && now - known.CheckedAt < CheckIntervalMs)
            {
                return known;
            }
            var info = new FileInfo(path);
            var stat = info.Exists ? new FileStat(true, info.LastWriteTimeUtc, info.Length, now) : new FileStat(false, DateTime.MinValue, 0, now);
            if (s_stats.Count >= MaxResolvedEntries)
            {
                s_stats.Clear();
            }
            s_stats[path] = stat;
            return stat;
        }

        /// <summary>
        /// An include as XSharpPreprocessor.ProcessIncludeFile finds it: the folder of the file, the include paths, the folder of the
        /// file again when it exists, the default include folders, the folder of the including file; the first existing file wins;
        /// otherwise the embedded header of that name.
        /// </summary>
        private static string ResolveInclude(CSharpParseOptions o, string fileName, string name, string? includer)
        {
            var dirs = new List<string?>();
            void add(string? dir)
            {
                if (!dirs.Contains(dir))
                {
                    dirs.Add(dir);
                }
            }
            try
            {
                add(Path.GetDirectoryName(fileName));
                foreach (var dir in o.IncludePaths)
                {
                    add(dir);
                }
                // the preprocessor adds the folder of an existing file here again: it is in the list already (no file query for it)
                var defaults = XSharpSpecificCompilationOptions.DefaultIncludeDir;
                if (!string.IsNullOrEmpty(defaults))
                {
                    foreach (var dir in defaults.Split(new[] { ';' }, StringSplitOptions.RemoveEmptyEntries))
                    {
                        add(dir);
                    }
                }
                if (includer != null)
                {
                    var includerFolder = Path.GetDirectoryName(includer);
                    if (!string.IsNullOrEmpty(includerFolder))
                    {
                        add(includerFolder);
                    }
                }
                bool rooted = Path.IsPathRooted(name);
                foreach (var dir in dirs)
                {
                    string full;
                    try
                    {
                        full = rooted || dir == null ? name : Path.Combine(dir, name);
                    }
                    catch (Exception)
                    {
                        continue;
                    }
                    var info = new FileInfo(full);
                    if (info.Exists)
                    {
                        return info.FullName + "|" + info.LastWriteTimeUtc.Ticks + "|" + info.Length;
                    }
                    if (rooted)
                    {
                        break;
                    }
                }
            }
            catch (Exception)
            {
                // an invalid path: the old path does not find the file on disk either
            }
            var baseName = Path.GetFileNameWithoutExtension(name).ToLowerInvariant();
            return XSharpPreprocessor.GetEmbeddedHeader(baseName) != null ? "embedded:" + baseName : "missing:" + name;
        }

        /// <summary>
        /// The key of a file layer: the header key, the path (compared ignoring case) and the directive texts joined with LF, compared in
        /// full; the dictionary hashes a 64-bit FNV-1a of the three.
        /// </summary>
        private sealed class FileKey : IEquatable<FileKey>
        {
            internal FileKey(string headerKey, string path, string text)
            {
                HeaderKey = headerKey;
                Path = path;
                Text = text;
                ulong hash = 14695981039346656037UL;
                hash = Fnv(hash, headerKey, false);
                hash = Fnv(hash, path, true);
                hash = Fnv(hash, text, false);
                Hash = hash;
            }

            internal readonly string HeaderKey;
            internal readonly string Path;
            internal readonly string Text;
            internal readonly ulong Hash;

            private static ulong Fnv(ulong hash, string s, bool upper)
            {
                foreach (char ch in s)
                {
                    hash ^= upper ? char.ToUpperInvariant(ch) : ch;
                    hash *= 1099511628211UL;
                }
                hash ^= 0xFFFF;     // the end of a part
                hash *= 1099511628211UL;
                return hash;
            }

            public bool Equals(FileKey? other)
                => other != null && Hash == other.Hash && string.Equals(HeaderKey, other.HeaderKey, StringComparison.Ordinal)
                   && string.Equals(Path, other.Path, StringComparison.OrdinalIgnoreCase) && string.Equals(Text, other.Text, StringComparison.Ordinal);

            public override bool Equals(object? obj) => Equals(obj as FileKey);

            public override int GetHashCode() => unchecked((int)Hash ^ (int)(Hash >> 32));

            /// <summary>The trace line of a latched failure (<see cref="Latch"/>): the file layer of the document.</summary>
            public override string ToString() => "file layer of " + Path;
        }

        private static FileKey KeyOf(string headerKey, string? path, IReadOnlyList<XsUdcDirective> directives)
        {
            var sb = new StringBuilder();
            for (int i = 0; i < directives.Count; i++)
            {
                if (i > 0)
                {
                    sb.Append('\n');
                }
                sb.Append(directives[i].Text);
            }
            return new FileKey(headerKey, path ?? "", sb.ToString());
        }

        // ---------------------------------------------------------------------------------------------------------
        // Lookup
        // ---------------------------------------------------------------------------------------------------------

        /// <summary>
        /// The cached rule set of the document <paramref name="path"/> with <paramref name="directives"/> (the header layer when it has
        /// none); false when it is not built (or no longer valid). Never builds.
        /// </summary>
        internal static bool TryGet(CSharpParseOptions o, string? path, IReadOnlyList<XsUdcDirective> directives, out XsUdcRuleSet set)
        {
            set = null!;
            var headerKey = HeaderKey(o, path);
            if (!TryGetValid(s_headers, headerKey, null, o, path, out var header))
            {
                return false;
            }
            if (!NeedsFileLayer(directives, o))
            {
                set = header;
                return true;
            }
            if (!TryGetValid(s_files, KeyOf(headerKey, path, directives), header, o, path, out var file))
            {
                return false;
            }
            set = file;
            return true;
        }

        /// <summary>
        /// The rule set of the document <paramref name="path"/> with <paramref name="directives"/>, built when it is not cached: one
        /// build per key, parallel callers wait for it and get the same instance. <paramref name="built"/>: this call built the set
        /// returned; <paramref name="headerBuilt"/>: this call built the header layer. An exception of the build reaches the caller
        /// and is latched for its key: later calls with that key rethrow the same exception object without building, for
        /// <see cref="CheckIntervalMs"/> or until <see cref="Clear"/> or a full table is cleared. A changed standard header (or a nested header it includes) gives another
        /// header key and a changed directive another file key; a changed file that a directive of the document includes does not.
        /// The keys have no lexer kind: both kinds build the same sets except for lines with a broken directive (the native build drops the line, the ANTLR build fails and is latched); this is safe because the switch is fixed per session (the parity gate).
        /// </summary>
        /// <param name="lexer">The lexer of a build (<see cref="BuildHeader"/>, <see cref="BuildFile"/>): the switch of the parse.</param>
        internal static XsUdcRuleSet GetOrBuild(CSharpParseOptions o, string? path, IReadOnlyList<XsUdcDirective> directives, out bool built, out bool headerBuilt,
            XsLexerKind lexer = XsLexerKind.Antlr)
        {
            var baseKey = BaseKey(o, path);
            var headerKey = baseKey + "\t" + ProbeSignature(o, path, s_headerProbes.TryGetValue(baseKey, out var probes) ? probes : Array.Empty<Probe>());
            var header = GetOrBuild(s_headers, headerKey, MaxHeaderEntries, null, o, path, () => BuildHeaderChecked(o, path, lexer), out headerBuilt);
            if (RegisterHeaderProbes(baseKey, header.Probes))
            {
                // the build tried an include the key did not name yet: the key of this folder names it now, and the layer is valid
                // for it (built from this folder, or found under a key whose probes this folder resolves alike)
                var newKey = HeaderKey(o, path);
                if (!string.Equals(newKey, headerKey, StringComparison.Ordinal) && s_headers.TryGetValue(headerKey, out var entry))
                {
                    s_headers.TryAdd(newKey, entry);
                }
                headerKey = newKey;
                if (!s_headers.TryGetValue(headerKey, out var current) || !current.Lazy.IsValueCreated || !ReferenceEquals(current.Lazy.Value, header))
                {
                    // another layer took the new key first (a parallel build): use that one
                    header = GetOrBuild(s_headers, headerKey, MaxHeaderEntries, null, o, path, () => BuildHeaderChecked(o, path, lexer), out bool rebuilt);
                    headerBuilt |= rebuilt;
                }
            }
            if (!NeedsFileLayer(directives, o))
            {
                built = headerBuilt;
                return header;
            }
            return GetOrBuild(s_files, KeyOf(headerKey, path, directives), MaxFileEntries, header, o, path, () =>
            {
                ThrowFaultForTests("file", path);
                long start = Stopwatch.GetTimestamp();
                long jit = JitTicks();
                var file = BuildFile(o, path, directives, header, lexer);
                Interlocked.Add(ref s_buildTicks, Stopwatch.GetTimestamp() - start);
                Interlocked.Add(ref s_buildJitTicks, JitTicks() - jit);
                Interlocked.Increment(ref s_fileLayersBuilt);
                return file;
            }, out built);
        }

        /// <summary>
        /// The directives of a file can change its rule set (the file needs a layer of its own). False when there are none, or
        /// when each is one of the directives a rules-only run never changes the rules or the defines with (#region, #endregion,
        /// #ifdef, #ifndef, #if, #else, #endif, #pragma, #nullable: they only push and pop the region and condition stacks or record a
        /// pragma or an error), so the header layer is the file's rule set: the same rules and defines at every ordinal, no own rules.
        /// A #pragma that today's preprocessor throws on (<see cref="XsDirectiveErrors.IsBrokenLine"/>) or that spans lines
        /// keeps the file layer, so the ANTLR build still fails on it and the native build drops it, as before.
        /// </summary>
        internal static bool NeedsFileLayer(IReadOnlyList<XsUdcDirective> directives, CSharpParseOptions o)
        {
            foreach (var directive in directives)
            {
                var text = directive.Text;
                int i = 0;
                while (i < text.Length && (text[i] == ' ' || text[i] == '\t'))
                {
                    i++;
                }
                if (i >= text.Length || text[i] != '#')
                {
                    return true;
                }
                int start = ++i;
                while (i < text.Length && char.IsLetter(text[i]))
                {
                    i++;
                }
                if (i < text.Length && (char.IsLetterOrDigit(text[i]) || text[i] == '_'))
                {
                    return true;
                }
                switch (text.Substring(start, i - start).ToLowerInvariant())
                {
                    case "region":
                    case "endregion":
                    case "ifdef":
                    case "ifndef":
                    case "if":
                    case "else":
                    case "endif":
                    case "nullable":
                        break;
                    case "pragma":
                        if (text.IndexOf('\n') >= 0 || text.IndexOf('\r') >= 0 || XsDirectiveErrors.IsBrokenLine(text, o))
                        {
                            return true;
                        }
                        break;
                    default:
                        return true;
                }
            }
            return false;
        }

        private static XsUdcRuleSet BuildHeaderChecked(CSharpParseOptions o, string? path, XsLexerKind lexer)
        {
            ThrowFaultForTests("header", path);
            long start = Stopwatch.GetTimestamp();
            long jit = JitTicks();
            var header = BuildHeader(o, path, lexer);
            long ticks = Stopwatch.GetTimestamp() - start;
            Interlocked.Add(ref s_buildJitTicks, JitTicks() - jit);
            Interlocked.Add(ref s_buildTicks, ticks);
            Interlocked.Add(ref s_headerBuildTicks, ticks);
            Interlocked.Increment(ref s_headerLayersBuilt);
            return header;
        }

        private static void ThrowFaultForTests(string layer, string? path)
        {
            var fault = BuildFaultForTests?.Invoke(layer, path ?? "");
            if (fault != null)
            {
                throw fault;
            }
        }

        /// <summary>
        /// Latches the first exception of a build of <paramref name="key"/> (<see cref="s_failures"/>, bound like the tables) and traces it
        /// once per latched key (the trace hook the token adapter uses for a failed preprocessor).
        /// </summary>
        private static void Latch(object key, Exception e)
        {
            if (s_failures.Count >= MaxFileEntries + MaxHeaderEntries)
            {
                s_failures.Clear();
            }
            if (s_failuresTraced.Count >= MaxFileEntries + MaxHeaderEntries)
            {
                s_failuresTraced.Clear();
            }
            s_failures[key] = new Failure(e, NowMs);
            if (s_failuresTraced.TryAdd(key, 0))
            {
                Trace.TraceWarning("XsUdcRuleSets: the UDC rule set build failed for '{0}', the IDE parse claims no UDC statement: {1}", key, e);
            }
        }

        /// <summary>The value of a built entry whose includes are unchanged (and whose header is <paramref name="header"/>); drops a stale entry.</summary>
        private static bool TryGetValid<TKey>(ConcurrentDictionary<TKey, Entry> table, TKey key, XsUdcRuleSet? header, CSharpParseOptions o, string? path, out XsUdcRuleSet set) where TKey : notnull
        {
            set = null!;
            if (!table.TryGetValue(key, out var entry) || !entry.Lazy.IsValueCreated)
            {
                return false;
            }
            var value = entry.Lazy.Value;
            if (!IsValid(entry, value, header, o, path))
            {
                Remove(table, key, entry);
                return false;
            }
            set = value;
            return true;
        }

        /// <summary>
        /// The set's header is <paramref name="header"/>, and (checked at most every <see cref="CheckIntervalMs"/>) its included files are
        /// unchanged and, for a file layer, every include its build looked for still resolves to the same file or miss from the folder of
        /// <paramref name="path"/> (a header layer's probes are part of its key).
        /// </summary>
        private static bool IsValid(Entry entry, XsUdcRuleSet set, XsUdcRuleSet? header, CSharpParseOptions o, string? path)
        {
            if (header != null && !ReferenceEquals(set.Header, header))
            {
                return false;
            }
            long now = NowMs;
            long checkedAt = Interlocked.Read(ref entry.CheckedAt);
            if (now - checkedAt < CheckIntervalMs)
            {
                return true;
            }
            if (!set.IncludesUnchanged() || (set.Header != null && !set.Header.IncludesUnchanged()))
            {
                return false;
            }
            if (set.Header != null && !string.Equals(ProbeSignature(o, path, set.Probes), set.ProbeSignature, StringComparison.Ordinal))
            {
                return false;
            }
            Interlocked.Exchange(ref entry.CheckedAt, now);
            return true;
        }

        private static XsUdcRuleSet GetOrBuild<TKey>(ConcurrentDictionary<TKey, Entry> table, TKey key, int max, XsUdcRuleSet? header, CSharpParseOptions o, string? path, Func<XsUdcRuleSet> build, out bool built) where TKey : notnull
        {
            while (true)
            {
                built = false;
                if (s_failures.TryGetValue(key, out var failure))
                {
                    long now = NowMs;
                    if (now >= failure.At && now - failure.At < CheckIntervalMs)
                    {
                        ExceptionDispatchInfo.Capture(failure.Exception).Throw();
                    }
                    // the latch expired (or comes from a test clock of another thread): build again
                    ((ICollection<KeyValuePair<object, Failure>>)s_failures).Remove(new KeyValuePair<object, Failure>(key, failure));
                }
                if (!table.TryGetValue(key, out var entry))
                {
                    if (table.Count >= max)
                    {
                        table.Clear();
                        s_failures.Clear();
                        Interlocked.Increment(ref s_tableClears);
                    }
                    bool ran = false;
                    // only the entry that goes into the table is ever run, and only its creator sees its flag
                    entry = table.GetOrAdd(key, _ => new Entry(() =>
                    {
                        ran = true;
                        return build();
                    }));
                    XsUdcRuleSet value;
                    try
                    {
                        value = entry.Lazy.Value;
                    }
                    catch (Exception e)
                    {
                        Latch(key, e);
                        Remove(table, key, entry);
                        throw;
                    }
                    built = ran;
                    return value;
                }
                XsUdcRuleSet existing;
                try
                {
                    existing = entry.Lazy.Value;
                }
                catch (Exception e)
                {
                    Latch(key, e);
                    Remove(table, key, entry);
                    throw;
                }
                if (IsValid(entry, existing, header, o, path))
                {
                    return existing;
                }
                Remove(table, key, entry);
            }
        }

        private static void Remove<TKey>(ConcurrentDictionary<TKey, Entry> table, TKey key, Entry entry) where TKey : notnull
            => ((ICollection<KeyValuePair<TKey, Entry>>)table).Remove(new KeyValuePair<TKey, Entry>(key, entry));

        // ---------------------------------------------------------------------------------------------------------
        // Builds
        // ---------------------------------------------------------------------------------------------------------

        /// <summary>A header layer built without the cache (the bench times it this way).</summary>
        /// <param name="lexer">The lexer of the empty text the run starts from and of the standard header and its includes
        /// (<see cref="XsAntlrTokens.Preprocessor"/>: with <see cref="XsLexerKind.Native"/> the preprocessor's include path lexes them natively,
        /// a broken directive line neutralized).</param>
        internal static XsUdcRuleSet BuildHeader(CSharpParseOptions o, string? path, XsLexerKind lexer = XsLexerKind.Antlr)
        {
            var fileName = XsTokenAdapter.PreprocessorFileName(path);
            var pp = XsAntlrTokens.Preprocessor(lexer, XsAntlrLexSite.UdcHeaderRules, "", fileName, o, PPMode.RulesOnly, null, out _);
            var probes = ObserveIncludes(pp);
            pp.PreProcess();
            var state = pp.State;
            var history = NewHistory(o, state.Defines);
            return new XsUdcRuleSet(null, state, 0, IncludesOf(pp), history, new int[1], new int[1], new HashSet<PPRule>(),
                probes, ProbeSignature(o, path, probes));
        }

        /// <summary>A file layer on <paramref name="header"/> built without the cache (the bench times it this way).</summary>
        /// <param name="lexer">The lexer of the synthetic source, of the open-comment check and of the files it includes
        /// (<see cref="XsAntlrTokens.Preprocessor"/>: with <see cref="XsLexerKind.Native"/> the include files are lexed natively, a broken
        /// directive line neutralized; a bare <c>#line</c> in an include made this build
        /// throw).</param>
        internal static XsUdcRuleSet BuildFile(CSharpParseOptions o, string? path, IReadOnlyList<XsUdcDirective> directives, XsUdcRuleSet header,
            XsLexerKind lexer = XsLexerKind.Antlr)
        {
            // the synthetic source: one directive per ordinal, and the ordinal of each of its lines
            var sb = new StringBuilder();
            var lineOrdinals = new List<int> { 0 };
            var firstLines = new int[directives.Count + 1];
            for (int k = 0; k < directives.Count; k++)
            {
                if (k > 0)
                {
                    sb.Append("\r\n");
                }
                var text = WithOpenCommentClosed(directives[k].Text, o, lexer);
                if (lexer == XsLexerKind.Native && XsDirectiveErrors.IsBrokenLine(text, o))
                {
                    // a line the preprocessor throws on is dropped here as in the file's lex; an #error keeps its ordinal
                    text = "#error";
                }
                sb.Append(text);
                firstLines[k + 1] = lineOrdinals.Count;
                int lines = 1 + LineBreaks(text);
                for (int j = 0; j < lines; j++)
                {
                    lineOrdinals.Add(k + 1);
                }
            }
            var fileName = XsTokenAdapter.PreprocessorFileName(path);
            var pp = XsAntlrTokens.Preprocessor(lexer, XsAntlrLexSite.UdcFileRules, sb.ToString(), fileName, o, PPMode.RulesOnly, header.EndState, out _);
            var history = NewHistory(o, header.EndState.Defines);
            var probes = ObserveIncludes(pp);
            pp.DefineObserver = (name, value) =>
            {
                if (!history.TryGetValue(name, out var entries))
                {
                    entries = new List<(int Ordinal, IList<XSharpToken>? Value)>();
                    history.Add(name, entries);
                }
                entries.Add((pp.DirectiveOrdinal, value));
            };
            pp.PreProcess();
            if (pp.DirectiveOrdinal != directives.Count)
            {
                // the directive list and the preprocessor count directives by separate rules; when
                // they disagree, rules and defines would apply at shifted ordinals and own rules would map to wrong lines, silently.
                // Thrown so that the caller's word-list fallback counts and logs it.
                throw new InvalidOperationException("The preprocessor counted " + pp.DirectiveOrdinal + " directive lines, the directive list has "
                    + directives.Count + ": " + path);
            }
            var state = pp.State;
            var own = new HashSet<PPRule>();
            foreach (var rule in state.Commands.Rules)
            {
                if (rule.InMainFile)
                {
                    own.Add(rule);
                }
            }
            foreach (var rule in state.Translates.Rules)
            {
                if (rule.InMainFile)
                {
                    own.Add(rule);
                }
            }
            return new XsUdcRuleSet(header, state, directives.Count, IncludesOf(pp), history, lineOrdinals.ToArray(), firstLines, own,
                probes, ProbeSignature(o, path, probes));
        }

        /// <summary>
        /// <paramref name="text"/> (a directive with its continuation lines) with "*/" appended when it ends inside a block comment
        /// (the lexer's ML_COMMENT runs to its end). In the document such a comment closes on a later line that is no directive; in
        /// the synthetic source of <see cref="BuildFile"/> it would run over the next directives, and the preprocessor would count
        /// fewer directives than the list (found by the directive-count check). The comment is hidden, so the
        /// directive's tokens stay those of the document. <paramref name="lexer"/> lexes the text (<see cref="XsAntlrTokens.Tokens"/>).
        /// </summary>
        internal static string WithOpenCommentClosed(string text, CSharpParseOptions o, XsLexerKind lexer)
        {
            if (text.IndexOf("/*", StringComparison.Ordinal) < 0)
            {
                return text;
            }
            foreach (var t in XsAntlrTokens.Tokens(lexer, XsAntlrLexSite.UdcCommentClose, text, "", o))
            {
                if (t.Type == XSharpLexer.ML_COMMENT && t.StopIndex >= text.Length - 1)
                {
                    var comment = t.Text;
                    if (comment.Length < 4 || !comment.EndsWith("*/", StringComparison.Ordinal))
                    {
                        return text + "*/";
                    }
                }
            }
            return text;
        }

        /// <summary>The includes a rules-only run looks for (found or not), each once, filled while it runs.</summary>
        private static List<Probe> ObserveIncludes(XSharpPreprocessor pp)
        {
            var probes = new List<Probe>();
            pp.IncludeObserver = (name, includer) =>
            {
                var probe = new Probe(name, includer);
                if (!probes.Contains(probe))
                {
                    probes.Add(probe);
                }
            };
            return probes;
        }

        /// <summary>The define history of a layer: every define of <paramref name="start"/> at ordinal 0, compared as the preprocessor compares defines.</summary>
        private static Dictionary<string, List<(int Ordinal, IList<XSharpToken>? Value)>> NewHistory(CSharpParseOptions o, IDictionary<string, IList<XSharpToken>> start)
        {
            var history = new Dictionary<string, List<(int Ordinal, IList<XSharpToken>? Value)>>(XSharpPreprocessor.DefineComparer(o));
            foreach (var define in start)
            {
                history[define.Key] = new List<(int Ordinal, IList<XSharpToken>? Value)> { (0, define.Value) };
            }
            return history;
        }

        private static IReadOnlyList<(string Path, DateTime Written, int Length)> IncludesOf(XSharpPreprocessor pp)
        {
            var result = new List<(string Path, DateTime Written, int Length)>(pp.IncludedFiles.Count);
            foreach (var include in pp.IncludedFiles)
            {
                (string, DateTime, int) item = (include.Key, DateTime.MinValue, include.Value?.Length ?? 0);
                try
                {
                    // a query up to CheckIntervalMs old: a file written since then differs from it at the next check, the set is rebuilt
                    var stat = Path.IsPathRooted(include.Key) ? Stat(include.Key) : null;
                    if (stat != null && stat.Exists)
                    {
                        item = (include.Key, stat.Written, (int)stat.Length);
                    }
                }
                catch (Exception)
                {
                    // not a path on disk: an embedded header
                }
                result.Add(item);
            }
            return result;
        }

        /// <summary>The line breaks in <paramref name="text"/> (CRLF, LF or CR each count once).</summary>
        private static int LineBreaks(string text)
        {
            int count = 0;
            for (int i = 0; i < text.Length; i++)
            {
                char c = text[i];
                if (c == '\n' || (c == '\r' && (i + 1 >= text.Length || text[i + 1] != '\n')))
                {
                    count++;
                }
            }
            return count;
        }
    }
}
