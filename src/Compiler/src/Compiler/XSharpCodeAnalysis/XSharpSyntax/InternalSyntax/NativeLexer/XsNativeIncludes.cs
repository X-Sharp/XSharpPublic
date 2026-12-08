//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.Threading;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.Text;
using static LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpLexer;
using XSharpPreprocessor = Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax.XSharpPreprocessor;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// The <c>#include</c> files of the native conditionals pass: <c>XSharpPreprocessor.ProcessIncludeFile</c> in
    /// ConditionalsOnly mode. An include is found as the preprocessor finds it (<see cref="Resolve"/>), read as it reads it, lexed
    /// natively with the main file's options and run through <see cref="XsNativeConditionals.RunInclude"/> with the same define
    /// state, the same <c>#if</c> stack and this handler (nested includes); <see cref="SortedFiles"/> lists the files as the
    /// preprocessor's <c>IncludedFiles</c> keys. One instance per file parse (not thread safe); the cache is shared.
    /// </summary>
    /// <remarks>
    /// The preprocessor's rules, reproduced: at most 16 nested includes (<c>MaxIncludeDepth</c>, a deeper <c>#include</c> is
    /// skipped); an obsolete include (<c>isObsoleteIncludeFile</c>) is skipped; a file that is not found (also not as an embedded
    /// standard header) is skipped; a file already on the include stack is listed but not processed again (<c>InsertStream</c>:
    /// the current file itself is not checked, so a file that includes itself is processed twice); without
    /// <c>ParseLevel.Complete</c> an include is processed only when it must be (<c>MustBeProcessed</c>) or the main file has
    /// <c>#ifdef</c> / <c>#ifndef</c> / <c>#else</c> / <c>#endif</c> (<c>HasPPIfdefs</c>). Today's path is taken
    /// (<see cref="XsLexRoute.AntlrIncludeText"/>) for an include with a <c>#text</c> / <c>#endtext</c> line, for a last line without a
    /// line end (<see cref="XsNativeConditionals.RunInclude"/>; the lexer does not produce one), and for script or macro-script
    /// options (the preprocessor lexes includes without them). An include name with invalid characters, an include
    /// that is not found or cannot be read are reported to the calling pass (<see cref="Directives"/>); the include's broken lines go
    /// into the cache entry, so a hit reports them as the cold run.
    /// <para>
    /// Cache: the define state after an include and the files it included, keyed by the options and include folders, the include
    /// (as found), its write time, the include depth, whether the <c>#if</c> stack is empty and the define state before it
    /// (<see cref="XsDefineState.Fingerprint"/>). The include folders add the main file's folder only when that file exists
    /// (<see cref="IncludeDirs"/>, as the preprocessor), so the header cache's probe file and an unsaved document get another
    /// context (<see cref="ContextKey"/>) than a saved file in the same folder: their entries stay apart, so the entries a header
    /// run stores (also one that started before a clear) are never used for the folder's saved files. The empty-stack bit: on an empty stack a stray <c>#else</c> / <c>#endif</c> in
    /// the include is ignored (the include still counts as balanced), on a non-empty one it pops the including file's block; the
    /// preprocessor's include cache has no such bit, so its warm result can differ from the cold one (upstream).
    /// As in the preprocessor's include cache, a hit is not taken when the include or one of its nested files is on the include
    /// stack, or a nested file on disk has another write time; an include is not stored when a nested include was not found or
    /// was recursive, or when it touched the including file's <c>#if</c> blocks (popped
    /// below its start or left blocks open; stricter than the preprocessor, which compares the stacks only at the end). About
    /// <see cref="MaxCacheEntries"/> entries, then the table is emptied (a store racing with the clear may go uncounted). Accepted as in the preprocessor: a nested include that
    /// a new file in an earlier folder would now shadow is not noticed until the entry goes (the header cache empties it with the
    /// preprocessor's include cache when a header resolves differently, <see cref="ClearCache"/>). The cache is independent of the
    /// preprocessor's include caches. It holds whether a processed file has a <c>#pragma</c> other than <c>warning(s)</c>
    /// (<see cref="PragmaOptions"/>: a file then takes today's path) and the pragma options the include collected
    /// (<see cref="Pragmas"/>, the standard header's), so a hit gives the same as the cold run; unlike the preprocessor's
    /// include cache, which drops them (upstream).
    /// </para>
    /// </remarks>
    internal sealed class XsNativeIncludes : IXsIncludeHandler
    {
        /// <summary><c>XSharpPreprocessor.MaxIncludeDepth</c> (its default; the IDE never sets it).</summary>
        private const int MaxIncludeDepth = 16;

        /// <summary>As the preprocessor's <c>MaxLightIncludeEntries</c>.</summary>
        private const int MaxCacheEntries = 8192;

        private readonly struct IncludedFile
        {
            internal readonly string Name;
            internal readonly bool OnDisk;
            internal readonly DateTime Written;

            internal IncludedFile(string name, bool onDisk, DateTime written)
            {
                Name = name;
                OnDisk = onDisk;
                Written = written;
            }
        }

        /// <summary>
        /// A cached include: the define state after it (never changed), the files it included, nested ones too, whether one of
        /// them has <c>#pragma options</c> (<see cref="PragmaOptions"/>), and the pragma options they collected, in order.
        /// </summary>
        private sealed class Entry
        {
            internal readonly XsDefineState State;
            internal readonly IncludedFile[] Nested;
            internal readonly bool Pragma;
            internal readonly XsPragmaOption[] Pragmas;

            /// <summary>The include's first broken line (<see cref="XsDirectiveSink.Pending"/>), 0 for none.</summary>
            internal readonly int BrokenLine;

            /// <summary>The lines the include and its nested files dropped (<see cref="XsDirectiveSink.Dropped"/>).</summary>
            internal readonly int Dropped;

            internal Entry(XsDefineState state, IncludedFile[] nested, bool pragma, XsPragmaOption[] pragmas, int brokenLine, int dropped)
            {
                State = state;
                Nested = nested;
                Pragma = pragma;
                Pragmas = pragmas;
                BrokenLine = brokenLine;
                Dropped = dropped;
            }
        }

        /// <summary>
        /// An include being processed: the files it includes, whether one has <c>#pragma options</c>, where its pragma options start
        /// in <see cref="_pragmas"/>, and whether its result may be cached.
        /// </summary>
        private sealed class Recording
        {
            internal readonly List<IncludedFile> Nested = new List<IncludedFile>();
            internal bool Pragma;
            internal bool Uncacheable;
            internal int PragmaStart;
        }

        private static readonly ConcurrentDictionary<string, Entry> s_cache = new ConcurrentDictionary<string, Entry>(StringComparer.Ordinal);
        private static int s_count;
        private static int s_hits;

        private readonly CSharpParseOptions _options;
        private readonly string _fileName;
        private readonly List<string> _includeDirs;
        private readonly bool _processAll;
        private readonly XsNativeLexer _lexer = new XsNativeLexer();
        /// <summary>The token buffers per include depth (a nested include lexes while the including file's tokens are in use).</summary>
        private readonly List<XsNativeTokens> _buffers = new List<XsNativeTokens>();
        /// <summary>The preprocessor's IncludedFiles keys (first spelling wins).</summary>
        private readonly HashSet<string> _files = new HashSet<string>(CaseInsensitiveComparison.Comparer);
        /// <summary>The input stack: the main file, then the includes being processed (the last one is the current file).</summary>
        private readonly List<string> _inputs = new List<string>();
        private readonly List<Recording> _recordings = new List<Recording>();
        private readonly List<XsPragmaOption> _pragmas = new List<XsPragmaOption>();
        /// <summary>The files on disk this instance processed (also from the cache), with the write time their text had.</summary>
        private readonly List<IncludedFile> _read = new List<IncludedFile>();
        private string? _contextKey;

        /// <summary>The include names of a file this instance lexed, with the write time of the text it lexed.</summary>
        private readonly struct RecordedNames
        {
            internal readonly bool OnDisk;
            internal readonly DateTime Written;
            internal readonly XsUdcRuleSets.Probe[] Names;

            internal RecordedNames(bool onDisk, DateTime written, XsUdcRuleSets.Probe[] names)
            {
                OnDisk = onDisk;
                Written = written;
                Names = names;
            }
        }

        /// <summary>Per lexed file the include names in it (<see cref="RecordIncludeNames"/>); null when not recorded.</summary>
        private Dictionary<string, RecordedNames>? _includeNames;

        /// <summary>
        /// Records the include names of every file this instance lexes from now on (<see cref="XsHeaderCache.AddIncludeNames(string, XsNativeTokens, string, CSharpParseOptions, List{XsUdcRuleSets.Probe})"/>
        /// on its arrays): the header cache takes them (<see cref="TryGetIncludeNames"/>) instead of lexing the files a second time
        /// An include taken from the cache is not lexed and has none.
        /// </summary>
        internal void RecordIncludeNames()
            => _includeNames ??= new Dictionary<string, RecordedNames>(CaseInsensitiveComparison.Comparer);

        /// <summary>
        /// The include names of <paramref name="file"/> (as <see cref="SortedFiles"/> lists it), with <paramref name="file"/> as their
        /// includer, when this instance lexed it and, for a file on disk, its text had the write time <paramref name="writeTicks"/> (UTC
        /// ticks): a file written since is lexed again by the caller.
        /// </summary>
        internal bool TryGetIncludeNames(string file, long writeTicks, out XsUdcRuleSets.Probe[] names)
        {
            if (_includeNames != null && _includeNames.TryGetValue(file, out var recorded) && (!recorded.OnDisk || recorded.Written.Ticks == writeTicks))
            {
                names = recorded.Names;
                if (names.Length > 0 && !string.Equals(names[0].Includer, file, StringComparison.Ordinal))
                {
                    // the list's spelling of the file (the first one included) differs from the one this lex had
                    names = Array.ConvertAll(names, p => new XsUdcRuleSets.Probe(p.Name, file));
                }
                return true;
            }
            names = null!;
            return false;
        }

        /// <param name="preprocessorFileName">The main file as the preprocessor gets it (<c>XsTokenAdapter.PreprocessorFileName</c>).</param>
        /// <param name="mainFileHasIfdefs">
        /// The main file has <c>#ifdef</c> / <c>#ifndef</c> / <c>#else</c> / <c>#endif</c> (<see cref="HasIfdefs"/>); read only when
        /// the options' ParseLevel is not Complete (the IDE never changes it).
        /// </param>
        internal XsNativeIncludes(CSharpParseOptions options, string preprocessorFileName, bool mainFileHasIfdefs = false)
        {
            _options = options;
            _fileName = preprocessorFileName;
            _includeDirs = IncludeDirs(options, preprocessorFileName);
            _processAll = options.ParseLevel == ParseLevel.Complete || mainFileHasIfdefs;
            _inputs.Add(preprocessorFileName);
        }

        /// <summary>Includes taken from the cache, all instances (tests).</summary>
        internal static int CacheHits => Volatile.Read(ref s_hits);

        /// <summary>Includes this instance took from the cache (tests: independent of other parses running in parallel).</summary>
        internal int Hits { get; private set; }

        /// <summary>
        /// A processed include (also one taken from the cache) has a <c>#pragma</c> other than <c>warning(s)</c>
        /// (<see cref="XsPpFlags.PragmaOptions"/>): the preprocessor would collect <c>#pragma options</c> the native path does not.
        /// </summary>
        internal bool PragmaOptions { get; private set; }

        /// <summary>
        /// The pragma options of the processed includes (also those taken from the cache), in the order the preprocessor collects
        /// them (<see cref="XsNativePragmas.TryParse"/> per <c>#pragma</c> line, active or not; a nested include's at its
        /// <c>#include</c>). Each line number is the line in the include that holds the pragma, as the preprocessor's.
        /// </summary>
        internal IReadOnlyList<XsPragmaOption> Pragmas => _pragmas;

        /// <summary>
        /// The broken directive lines of the file's run: <see cref="Include"/> sets <see cref="XsDirectiveSink.Problem"/>
        /// for an include it cannot process (an invalid name, not found, unreadable), and the passes record the rest.
        /// </summary>
        public XsDirectiveSink Directives { get; } = new XsDirectiveSink();

        /// <summary>Collects the pragma option of an include's <c>#pragma</c> line (<see cref="IXsIncludeHandler.Pragma"/>).</summary>
        public void Pragma(string source, XsNativeTokens tokens, List<int> line)
        {
            if (XsNativePragmas.TryParse(source, tokens, line, _options.Dialect, out var pragma))
            {
                _pragmas.Add(pragma);
            }
        }

        /// <summary>
        /// Lists <paramref name="files"/> as included before the file's own includes: the files of the standard header, which the
        /// preprocessor processes first (its IncludedFiles keys keep the first spelling).
        /// </summary>
        internal void AddHeaderFiles(IEnumerable<string> files)
        {
            foreach (var file in files)
            {
                _files.Add(file);
            }
        }

        /// <summary>
        /// Empties the include cache (with the preprocessor's include cache, when a header resolves differently: XsHeaderCache).
        /// No epoch: a pass that started before the clear can store an entry with the old nested resolution afterwards (accepted,
        /// as for the preprocessor's cache; a hit re-checks write times only).
        /// </summary>
        internal static void ClearCache()
        {
            s_cache.Clear();
            Interlocked.Exchange(ref s_count, 0);
        }

        /// <summary>
        /// True when a file on disk this instance processed now has another write time than the text it processed (written, or
        /// gone, since): the header cache then does not store its result as current.
        /// </summary>
        internal bool WrittenSinceRead()
        {
            foreach (var file in _read)
            {
                try
                {
                    if (File.GetLastWriteTimeUtc(file.Name) != file.Written)
                    {
                        return true;
                    }
                }
                catch (Exception e) when (e is IOException or UnauthorizedAccessException or ArgumentException or NotSupportedException)
                {
                    return true;
                }
            }
            return false;
        }

        /// <summary>The files included so far (the preprocessor's IncludedFiles keys), in ordinal order.</summary>
        internal ImmutableArray<string> SortedFiles()
        {
            var files = new string[_files.Count];
            _files.CopyTo(files);
            Array.Sort(files, StringComparer.Ordinal);
            return ImmutableArray.Create(files);
        }

        /// <summary>
        /// The preprocessor's include folders (<c>_includeDirs</c>): the options' include paths, the folder of the file when it
        /// exists, the default include folders.
        /// </summary>
        internal static List<string> IncludeDirs(CSharpParseOptions options, string preprocessorFileName)
        {
            var dirs = new List<string>(options.IncludePaths);
            if (!string.IsNullOrEmpty(preprocessorFileName) && File.Exists(preprocessorFileName))
            {
                dirs.Add(Path.GetDirectoryName(preprocessorFileName)!);
            }
            var defaults = XSharpSpecificCompilationOptions.DefaultIncludeDir;
            if (!string.IsNullOrEmpty(defaults))
            {
                dirs.AddRange(defaults.Split(new[] { ';' }, StringSplitOptions.RemoveEmptyEntries));
            }
            return dirs;
        }

        /// <summary>
        /// The first existing file <c>ProcessIncludeFile</c> tries for <paramref name="includeName"/>: in the folder of the file, in
        /// <paramref name="includePaths"/> (<see cref="IncludeDirs"/>), in the folder of <paramref name="includingFile"/> (the file
        /// with the <c>#include</c>, null for the main file); a rooted name as given. Null when none exists (the preprocessor then
        /// tries the embedded headers).
        /// </summary>
        internal static string? Resolve(string includeName, string preprocessorFileName, IReadOnlyList<string> includePaths, string? includingFile)
        {
            foreach (var path in Candidates(includeName, preprocessorFileName, includePaths, includingFile))
            {
                return path;
            }
            return null;
        }

        /// <summary>The existing files <c>ProcessIncludeFile</c> tries, in order (a rooted name once per folder, as there).</summary>
        private static IEnumerable<string> Candidates(string includeName, string preprocessorFileName, IReadOnlyList<string> includePaths, string? includingFile)
        {
            var dirs = new List<string?> { Path.GetDirectoryName(preprocessorFileName) };
            foreach (var p in includePaths)
            {
                if (!dirs.Contains(p))
                {
                    dirs.Add(p);
                }
            }
            if (includingFile != null)
            {
                var path = Path.GetDirectoryName(includingFile);
                if (!string.IsNullOrEmpty(path) && !dirs.Contains(path))
                {
                    dirs.Add(path);
                }
            }
            bool rooted = Path.IsPathRooted(includeName);
            foreach (var p in dirs)
            {
                string fullPath;
                try
                {
                    fullPath = rooted || p == null ? includeName : Path.Combine(p, includeName);
                }
                catch (Exception)
                {
                    continue;
                }
                if (File.Exists(fullPath))
                {
                    yield return fullPath;
                }
            }
        }

        /// <summary>The main file has <c>#ifdef</c>, <c>#ifndef</c>, <c>#else</c> or <c>#endif</c> (<c>XSharpLexer.HasPPIfdefs</c>).</summary>
        internal static bool HasIfdefs(XsNativeTokens tokens)
        {
            for (int i = 0; i < tokens.Count; i++)
            {
                switch (tokens.Type[i])
                {
                    case PP_IFDEF:
                    case PP_IFNDEF:
                    case PP_ELSE:
                    case PP_ENDIF:
                        return true;
                }
            }
            return false;
        }

        /// <summary><c>XSharpLexer.MustBeProcessed</c>: messages, UDCs, includes, macros or <c>#ifdef</c> family directives.</summary>
        private static bool MustBeProcessed(XsNativeTokens tokens)
        {
            for (int i = 0; i < tokens.Count; i++)
            {
                switch (tokens.Type[i])
                {
                    case PP_ERROR:
                    case PP_WARNING:
                    case PP_COMMAND:
                    case PP_TRANSLATE:
                    case PP_INCLUDE:
                    case MACRO:
                    case PP_IFDEF:
                    case PP_IFNDEF:
                    case PP_ELSE:
                    case PP_ENDIF:
                        return true;
                }
            }
            return false;
        }

        /// <summary><c>isObsoleteIncludeFile</c>: a VO SDK header whose defines come from a referenced assembly.</summary>
        private bool IsObsolete(string includeName)
        {
            var runtime = _options.RuntimeAssemblies;
            bool sdkdefs = runtime.HasFlag(RuntimeAssemblies.SdkDefines);
            switch (Path.GetFileName(includeName).ToLowerInvariant())
            {
                case "errorcodes.vh":
                case "set.vh":
                case "set.ch":
                case "directry.ch":
                case "vosystemlibrary.vh":
                    return sdkdefs || runtime.HasFlag(RuntimeAssemblies.XSharpCore);
                case "voguiclasses.vh":
                    return sdkdefs || runtime.HasFlag(RuntimeAssemblies.VoGui);
                case "vointernetclasses.vh":
                    return sdkdefs || runtime.HasFlag(RuntimeAssemblies.VoInet);
                case "vorddclasses.vh":
                    return sdkdefs || runtime.HasFlag(RuntimeAssemblies.VoRdd);
                case "voreportclasses.vh":
                    return sdkdefs || runtime.HasFlag(RuntimeAssemblies.VoReport);
                case "vosqlclasses.vh":
                    return sdkdefs || runtime.HasFlag(RuntimeAssemblies.VoSql);
                case "vosystemclasses.vh":
                    return sdkdefs || runtime.HasFlag(RuntimeAssemblies.VoSystem);
                case "vowin32apilibrary.vh":
                    return sdkdefs || runtime.HasFlag(RuntimeAssemblies.VoWin32);
                case "class.ch":
                    return runtime.HasFlag(RuntimeAssemblies.XSharpXPP);
                default:
                    return false;
            }
        }

        public XsLexRoute Include(string includeName, int tokenIndex, XsDefineState state, XsPpConditions conditions)
        {
            int depth = _inputs.Count - 1;
            if (depth == MaxIncludeDepth)
            {
                return XsLexRoute.Native;
            }
            if (XsDirectiveErrors.IsInvalidPath(includeName))
            {
                // the preprocessor throws here (.NET Framework); the caller's pass drops the line
                Directives.Problem = XsDirectiveErrorKind.IncludePathInvalid;
                return XsLexRoute.Native;
            }
            if (IsObsolete(includeName))
            {
                return XsLexRoute.Native;
            }
            // ProcessIncludeFile: the first file on disk that can be read (a rooted name: only the first one tried)
            bool rooted = Path.IsPathRooted(includeName);
            string? name = null, text = null, key = null;
            bool onDisk = true;
            DateTime written = default;
            // the key part of the state before the include: depth, whether the #if stack is empty (then a stray #else / #endif
            // in the include is ignored, otherwise it pops the including file's block), the defines
            string before = depth + "\u0001" + (conditions.Count == 0 ? "e" : "n") + "\u0001" + state.Fingerprint();
            bool unreadable = false;
            foreach (var fullPath in Candidates(includeName, _fileName, _includeDirs, _inputs[_inputs.Count - 1]))
            {
                if (TryCached(fullPath, onDisk: true, before, state, out key, out written))
                {
                    return XsLexRoute.Native;
                }
                text = Read(fullPath, out name);
                unreadable |= name == null;
                if (rooted || name != null)
                {
                    break;
                }
            }
            if (name == null)
            {
                var embedded = XSharpPreprocessor.GetEmbeddedHeader(Path.GetFileNameWithoutExtension(includeName).ToLowerInvariant());
                if (embedded != null)
                {
                    onDisk = false;
                    if (TryCached(includeName, onDisk: false, before, state, out key, out written))
                    {
                        return XsLexRoute.Native;
                    }
                    name = includeName;
                    text = embedded;
                }
            }
            if (name == null || text == null)
            {
                // not found: the result of the includes being processed depends on a file that may appear later. The
                // preprocessor's error (unreadable when a file was found but its read failed) becomes the caller's diagnostic
                MarkUncacheable();
                Directives.Problem = unreadable ? XsDirectiveErrorKind.IncludeUnreadable : XsDirectiveErrorKind.IncludeNotFound;
                return XsLexRoute.Native;
            }
            AddFile(name, onDisk, written);
            if (_options.Kind == SourceCodeKind.Script || _options.MacroScript)
            {
                return XsLexRoute.AntlrIncludeText;
            }
            while (_buffers.Count <= depth)
            {
                _buffers.Add(new XsNativeTokens());
            }
            var tokens = _buffers[depth];
            _lexer.Lex(text, _options, tokens);
            if (_includeNames != null)
            {
                var names = new List<XsUdcRuleSets.Probe>();
                XsHeaderCache.AddIncludeNames(text, tokens, name, _options, names);
                _includeNames[name] = new RecordedNames(onDisk, written, names.ToArray());
            }
            if (!_processAll && !MustBeProcessed(tokens))
            {
                return XsLexRoute.Native;
            }
            // InsertStream: a file on the stack below the current one is not processed again
            for (int k = 0; k < _inputs.Count - 1; k++)
            {
                if (string.Compare(_inputs[k], name, true) == 0)
                {
                    MarkUncacheable();
                    return XsLexRoute.Native;
                }
            }
            var recording = new Recording { PragmaStart = _pragmas.Count };
            _inputs.Add(name);
            _recordings.Add(recording);
            if ((tokens.Flags & XsPpFlags.PragmaOptions) != 0)
            {
                // processed: the preprocessor would collect its #pragma options (conservative: also one in an inactive block)
                MarkPragma();
            }
            int start = conditions.Count;
            int low = conditions.Low;
            conditions.Low = start;
            // the caller's pass set Pending to 0; after the run it is this include's first broken line
            int dropped = Directives.Dropped;
            XsLexRoute route;
            try
            {
                route = XsNativeConditionals.RunInclude(text, tokens, state, this, conditions);
            }
            finally
            {
                _inputs.RemoveAt(_inputs.Count - 1);
                _recordings.RemoveAt(_recordings.Count - 1);
            }
            bool balanced = conditions.Low == start && conditions.Count == start;
            conditions.Low = Math.Min(low, conditions.Low);
            if (route != XsLexRoute.Native)
            {
                // a #text / #endtext line in the include (a #text in a UDC result, as in the standard header, is no such line)
                return route == XsLexRoute.AntlrText ? XsLexRoute.AntlrIncludeText : route;
            }
            if (balanced && !recording.Uncacheable && key != null)
            {
                Store(key, state, recording, _pragmas.GetRange(recording.PragmaStart, _pragmas.Count - recording.PragmaStart).ToArray(),
                    Directives.Pending, Directives.Dropped - dropped);
            }
            return XsLexRoute.Native;
        }

        /// <summary><c>readFileContents</c>: the text and the full name of the file, null when it cannot be read.</summary>
        private static string? Read(string fullPath, out string? name)
        {
            try
            {
                using (var data = new FileStream(fullPath, FileMode.Open, FileAccess.Read, FileShare.ReadWrite, bufferSize: 1, options: FileOptions.None))
                {
                    name = data.Name;
                    SourceText? text;
                    try
                    {
                        text = EncodedStringText.Create(data, null, SourceHashAlgorithm.Sha1);
                    }
                    catch (Exception)
                    {
                        text = null;
                    }
                    text ??= EncodedStringText.Create(data);
                    return text.ToString();
                }
            }
            catch (Exception)
            {
                name = null;
                return null;
            }
        }

        private void AddFile(string name, bool onDisk, DateTime written)
        {
            _files.Add(name);
            if (onDisk)
            {
                _read.Add(new IncludedFile(name, onDisk, written));
            }
            foreach (var recording in _recordings)
            {
                recording.Nested.Add(new IncludedFile(name, onDisk, written));
            }
        }

        private void MarkUncacheable()
        {
            foreach (var recording in _recordings)
            {
                recording.Uncacheable = true;
            }
        }

        private void MarkPragma()
        {
            PragmaOptions = true;
            foreach (var recording in _recordings)
            {
                recording.Pragma = true;
            }
        }

        private bool IsOnInputStack(string name)
        {
            foreach (var input in _inputs)
            {
                if (string.Equals(name, input, StringComparison.OrdinalIgnoreCase))
                {
                    return true;
                }
            }
            return false;
        }

        /// <summary>
        /// The options, the main file's folder and the include folders: what the result of an include depends on besides its
        /// own key parts (the lexer, the macros, the define comparer and where nested includes are found).
        /// </summary>
        private string ContextKey()
            => _contextKey ??= XsHeaderCache.KeyOf(_options, _fileName) + "\u0002" + _options.Kind + "\u0002" + _processAll + "\u0002" + string.Join("|", _includeDirs);

        /// <summary>
        /// The preprocessor's <c>tryApplyCachedInclude</c>: when the cache has this include for the current state, applies it
        /// (define state, included files) and returns true; otherwise returns false with the key to store the result under.
        /// </summary>
        /// <param name="path">The include as found (the folder combined with the name), or the name of an embedded header.</param>
        /// <param name="before">The key part of the state before the include (depth, empty <c>#if</c> stack, defines).</param>
        private bool TryCached(string path, bool onDisk, string before, XsDefineState state, out string key, out DateTime written)
        {
            written = onDisk ? File.GetLastWriteTimeUtc(path) : DateTime.MinValue;
            key = ContextKey() + "\u0004" + path + "\u0001" + written.Ticks + "\u0001" + before;
            // the name the uncached path lists: the full name FileStream.Name gives
            var name = onDisk ? Path.GetFullPath(path) : path;
            if (!s_cache.TryGetValue(key, out var entry) || IsOnInputStack(name))
            {
                return false;
            }
            foreach (var nested in entry.Nested)
            {
                if (IsOnInputStack(nested.Name) || (nested.OnDisk && File.GetLastWriteTimeUtc(nested.Name) != nested.Written))
                {
                    return false;
                }
            }
            state.CopyFrom(entry.State);
            AddFile(name, onDisk, written);
            foreach (var nested in entry.Nested)
            {
                AddFile(nested.Name, nested.OnDisk, nested.Written);
            }
            if (entry.Pragma)
            {
                MarkPragma();
            }
            _pragmas.AddRange(entry.Pragmas);
            // the broken lines of the cold run (the caller's pass set Pending to 0)
            Directives.Dropped += entry.Dropped;
            if (Directives.Pending == 0)
            {
                Directives.Pending = entry.BrokenLine;
            }
            Interlocked.Increment(ref s_hits);
            Hits++;
            return true;
        }

        private static void Store(string key, XsDefineState state, Recording recording, XsPragmaOption[] pragmas, int brokenLine, int dropped)
        {
            if (Volatile.Read(ref s_count) >= MaxCacheEntries)
            {
                s_cache.Clear();
                Interlocked.Exchange(ref s_count, 0);
            }
            var entry = new Entry(state.Clone(), recording.Nested.ToArray(), recording.Pragma, pragmas, brokenLine, dropped);
            if (s_cache.TryAdd(key, entry))
            {
                Interlocked.Increment(ref s_count);
            }
            else
            {
                s_cache[key] = entry;
            }
        }
    }
}
