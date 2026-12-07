//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.Linq;
using System.Text;
using System.Threading;
#if !MACROCOMPILER
using Antlr4.Runtime;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis.Text;
#endif
namespace Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// The modes of the preprocessor for the IDE: conditionals-only (with its own include cache), rules-only and match
    /// (<see cref="PPMode"/>). The compile path enters none of them; the macro compiler does not need this file.
    /// </summary>
    internal partial class XSharpPreprocessor
    {
        /// <summary>
        /// Conditionals-only mode for an IDE parse that only wants <see cref="MarkInactiveCode"/>: the preprocessor processes
        /// #define/#undef, #if/#ifdef/#ifndef/#else/#endif and #include (with the standard header and nested includes) exactly as
        /// before, but builds no #command/#translate rules (also not for a pseudo function #define), does no define, macro or UDC
        /// substitution in active lines and returns no output tokens. Only set through the constructor, together with
        /// markInactiveCode; the compiler and the VSParser build never set it.
        /// </summary>
        internal bool ConditionalsOnly { get; }

        /// <summary>The number of #command/#translate rules (including pseudo function #defines) the preprocessor built; tests.</summary>
        internal int UdcRuleCount => _cmdRules.Count + _transRules.Count;

        /// <summary><see cref="PPMode.Compiler"/> for the old constructor; set by the constructor with a mode.</summary>
        internal PPMode Mode { get; } = PPMode.Compiler;

        /// <summary>
        /// <see cref="PPMode.RulesOnly"/>: the number of lines of the main file read so far whose first token is on the preprocessor
        /// channel (incremented in <see cref="PreProcess"/> before the line is processed). Lines whose first such token comes from an
        /// include file do not count; the standard header is ordinal 0. Stays 0 in the other modes.
        /// </summary>
        internal int DirectiveOrdinal { get; private set; }

        /// <summary>
        /// <see cref="PPMode.RulesOnly"/>: called with the name and the value of every #define the run sets, and with the name and null
        /// for every #define it removes.
        /// </summary>
        internal Action<string, IList<XSharpToken>> DefineObserver { get; set; }

        /// <summary>
        /// <see cref="PPMode.RulesOnly"/>: called for every include file the run looks for (found or not, the standard header included)
        /// with the name of the #include and the source name of the file that holds it (null for the standard header).
        /// </summary>
        internal Action<string, string> IncludeObserver { get; set; }

        /// <summary>The rules and the defines of this preprocessor (after <see cref="PreProcess"/>: its state at the end of the input).</summary>
        internal PPState State => new PPState(_cmdRules, _transRules, _symbolDefines);

        /// <summary>
        /// <see cref="PPMode.Match"/>: called with the rule and the tokens it matched (<see cref="PPRule.Matches(IList{XSharpToken}, out PPMatchRange[], out List{XSharpToken})"/>)
        /// after every rule match of the translate and the command pass, before the rule's result replaces the tokens. Null in the other
        /// modes. The compiler build does not mark tokens itself, so the observer can (the VSParser build marks inside the rule match).
        /// </summary>
        internal Action<PPRule, List<XSharpToken>> MatchObserver { get; set; }

        /// <summary>The highest rule ordinal (<see cref="PPRule.Ordinal"/>) the translate and the command pass try; every rule by default.</summary>
        internal int MaxRuleOrdinal { get; set; } = int.MaxValue;

        /// <summary>
        /// <see cref="PPMode.Match"/>: the passes (defines, translates, commands) one run may make over its lines, nested lines included.
        /// Two commands that produce each other (#xcommand AA &lt;x&gt; => BB &lt;x&gt; and back) start a new pass after every command
        /// pass, each with fresh recursion checks, so in the XSharp.CodeAnalysis build the pass loop of <see cref="doNormalLine"/> does
        /// not end on its own (seen with the old constructor too; the VSParser build stops). A statement without such a cycle needs a few
        /// passes; in the cycle every pass after the first command match works on the copies a rule result made, which are never reported.
        /// </summary>
        internal const int MaxMatchPasses = 256;

        int _matchPasses;

        /// <summary><see cref="PPMode.Match"/>: the run stopped at <see cref="MaxMatchPasses"/> (counted by the UDC matcher).</summary>
        internal bool MatchPassLimitReached => _matchPasses > MaxMatchPasses;

#if !MACROCOMPILER
        /// <summary>
        /// An IDE run of the shared preprocessor in <paramref name="mode"/> (<see cref="PPMode.RulesOnly"/> or <see cref="PPMode.Match"/>):
        /// <see cref="MarkInactiveCode"/> is on, no .ppo file is read, written or deleted. The compiler and the VSParser build keep the
        /// other constructor.
        /// </summary>
        /// <param name="start">
        /// Null: the standard header is included as the other constructor includes it (the header layer of a rule set), and the defines
        /// of the command line are added. Otherwise the state the run starts from, and no header is included: a
        /// <see cref="PPMode.RulesOnly"/> run clones its rule dictionaries and copies its defines into a new dictionary with
        /// <see cref="DefineComparer"/>, so the start state never changes; a <see cref="PPMode.Match"/> run reads it as given.
        /// </param>
        internal XSharpPreprocessor(XSharpLexer lexer, ITokenStream lexerStream, CSharpParseOptions options, string fileName, PPMode mode, PPState start, IList<ParseErrorData> parseErrors)
            : this(new XSharpLexerServices(lexer), lexerStream, options, fileName, mode, start, parseErrors)
        {
        }
#endif

        /// <summary>The constructor above with the lexer's services supplied by the caller (<see cref="IPPLexerServices"/>).</summary>
        internal XSharpPreprocessor(IPPLexerServices services, ITokenStream lexerStream, CSharpParseOptions options, string fileName, PPMode mode, PPState start, IList<ParseErrorData> parseErrors)
        {
            if (mode == PPMode.Compiler)
            {
                throw new ArgumentException("The compiler mode has its own constructor", nameof(mode));
            }
            Mode = mode;
            MarkInactiveCode = true;
            ConditionalsOnly = false;
            PPIncludeFile.ClearOldIncludes();
            Pragmas = new List<PragmaBase>();

            _services = services;
            _includePartition = GetIncludeCachePartition(services);
            _lexerStream = lexerStream;
            _options = options;
            _fileName = fileName;
            _encoding = null;
#if VSPARSER
            _checksumAlgorithm = SourceHashAlgorithm.None;
#else
            // as the IDE parse (XsTokenAdapter) runs the preprocessor
            _checksumAlgorithm = SourceHashAlgorithm.Sha1;
#endif
            _parseErrors = parseErrors;
            _includeDirs = options.IncludePaths != null ? new List<string>(options.IncludePaths) : new List<string>();
            if (!string.IsNullOrEmpty(fileName) && File.Exists(fileName))
            {
                _includeDirs.Add(Path.GetDirectoryName(fileName));
            }
            // Add default IncludeDirs;
            if (!string.IsNullOrEmpty(DefaultIncludeDir))
            {
                string[] paths = DefaultIncludeDir.Split(new[] { ';' }, StringSplitOptions.RemoveEmptyEntries);
                foreach (var path in paths)
                {
                    _includeDirs.Add(path);
                }
            }

            inputs = new InputState(lexerStream, fileName);
            if (start == null)
            {
                _symbolDefines = new Dictionary<string, IList<XSharpToken>>(DefineComparer(_options));
                // Add defines from the command line.
                if (options.PreprocessorSymbols != null)
                {
                    foreach (var symbol in options.PreprocessorSymbols)
                    {
                        _symbolDefines[symbol] = new List<XSharpToken>();
                    }
                }
            }
            else if (mode == PPMode.RulesOnly)
            {
                _cmdRules = start.Commands.Clone();
                _transRules = start.Translates.Clone();
                _symbolDefines = new Dictionary<string, IList<XSharpToken>>(start.Defines, DefineComparer(_options));
            }
            else
            {
                _cmdRules = start.Commands;
                _transRules = start.Translates;
                _symbolDefines = start.Defines;
            }
            // doNormalLine only matches when these are set (doUDCDirective sets them for the rules it adds)
            _hasCommandrules = _cmdRules.Count > 0;
            _hasTransrules = _transRules.Count > 0;

            initStdDefines(fileName, includeStandardHeader: start == null);
        }

        /// <summary>
        /// The first token of <paramref name="line"/> that is not hidden (on the default or the preprocessor channel, as
        /// <see cref="getFirstTokenType"/> reads it) is on the preprocessor channel: a directive line.
        /// </summary>
        static bool IsDirectiveLine(IList<XSharpToken> line)
        {
            for (int i = 0; i < line.Count; i++)
            {
                switch (line[i].Channel)
                {
                    case Channel.Default:
                        return false;
                    case Channel.PreProcessor:
                        return true;
                    default:
                        break;
                }
            }
            return false;
        }

        /// <summary>
        /// <see cref="IsDirectiveLine"/>, and that first token comes from the main file, not from an include file. The file of the
        /// line's first token decides: an include file whose last line holds only blanks (no line break behind them) is read
        /// together with the next line of the main file, which then starts with the include's blanks.
        /// </summary>
        static bool IsMainFileDirectiveLine(IList<XSharpToken> line)
        {
            for (int i = 0; i < line.Count; i++)
            {
                switch (line[i].Channel)
                {
                    case Channel.Default:
                        return false;
                    case Channel.PreProcessor:
                        return !line[i].FromInclude;
                    default:
                        break;
                }
            }
            return false;
        }

        /// <summary>
        /// <see cref="PPMode.Match"/>: reads the lines of the input as <see cref="PreProcess"/> does and runs each through
        /// <see cref="ProcessLine"/>, for the <see cref="MatchObserver"/> only: no output, no .ppo, no end of file checks.
        /// </summary>
        internal void MatchAll()
        {
            Debug.Assert(Mode == PPMode.Match);
            var omitted = new List<XSharpToken>();
            XSharpToken t = Lt();
            while (t.Type != XSharpLexer.EOF)
            {
                var line = ReadLine(omitted);
                t = Lt();
                Consume();
                if (line.Count > 0)
                {
                    ProcessLine(line, false);
                }
            }
        }

        #region Conditionals-only include cache
        /// <summary>
        /// One processed include in <see cref="ConditionalsOnly"/> mode: the define state after it and the files it included.
        /// Immutable once stored, shared between threads (the define token lists are only read in this mode).
        /// </summary>
        internal sealed class LightIncludeEntry
        {
            internal readonly KeyValuePair<string, IList<XSharpToken>>[] Defines;
            internal readonly SourceText Text;
            internal readonly LightIncludedFile[] Nested;

            internal LightIncludeEntry(KeyValuePair<string, IList<XSharpToken>>[] defines, SourceText text, LightIncludedFile[] nested)
            {
                Defines = defines;
                Text = text;
                Nested = nested;
            }
        }

        /// <summary>A file an include included (directly or nested), as it went into <see cref="IncludedFiles"/>.</summary>
        internal readonly struct LightIncludedFile
        {
            internal readonly string Name;
            internal readonly SourceText Text;
            /// <summary>False for an embedded standard header (nothing on disk to check).</summary>
            internal readonly bool OnDisk;
            internal readonly DateTime Written;

            internal LightIncludedFile(string name, SourceText text, bool onDisk, DateTime written)
            {
                Name = name;
                Text = text;
                OnDisk = onDisk;
                Written = written;
            }
        }

        /// <summary>The recording of an include that is being processed (attached to its <see cref="InputState"/>).</summary>
        internal sealed class LightIncludeRecording
        {
            internal readonly string Key;
            internal readonly SourceText Text;
            internal readonly bool[] DefStates;
            internal readonly int Regions;
            internal readonly List<LightIncludedFile> Nested = new();
            /// <summary>Set when the result depends on more than the key (an #if that uses __LINE__, __FILE__, __TIME__, ...).</summary>
            internal bool Uncacheable;

            internal LightIncludeRecording(string key, SourceText text, bool[] defStates, int regions)
            {
                Key = key;
                Text = text;
                DefStates = defStates;
                Regions = regions;
            }
        }

        /// <summary>
        /// Conditionals-only mode: the define state an include produces, keyed by the resolved include, its last write time, the
        /// include depth, the options that affect #if evaluation, the define state before the include and the include folders
        /// (the folder of the including file comes first, so it is part of the key). The compiler-shared
        /// <see cref="PPIncludeFile"/> cache is not involved.
        /// </summary>
        /// <remarks>
        /// Known limitation: on a hit the nested includes are not resolved again, only their timestamps are checked. A file that
        /// appears later in an earlier search folder (other than the including file's folder, which is in the key) and would now
        /// shadow a nested include is not noticed until the entry goes (a timestamp change or the cache being cleared). An include
        /// whose nested include was not found or could not be read is never cached, so creating that file is noticed.
        /// </remarks>
        static readonly ConcurrentDictionary<string, LightIncludeEntry> s_lightIncludes = new(StringComparer.Ordinal);

        /// <summary>
        /// The same results without the include folders, plus the files the include resolved to: files in different folders
        /// that resolve the same includes share one <see cref="LightIncludeEntry"/> (and its define tokens).
        /// </summary>
        static readonly ConcurrentDictionary<string, LightIncludeEntry> s_lightResults = new(StringComparer.Ordinal);

        /// <summary>Option fingerprints (long strings) mapped to short ids for the keys; ids are never reused.</summary>
        static readonly ConcurrentDictionary<string, int> s_lightOptionIds = new(StringComparer.Ordinal);
        static int s_lastLightOptionId;

        /// <summary>Upper bound of the conditionals-only cache tables; when one is reached they are cleared (old timestamps and defines pile up).</summary>
        const int MaxLightIncludeEntries = 8192;

        /// <summary>Macros whose value depends on the position or the time; an #if inside an include that uses one is not cached.</summary>
        static readonly HashSet<string> s_volatileMacros = new(StringComparer.OrdinalIgnoreCase)
        {
            "__FILE__", "__MODULE__", "__SRCLOC__", "__LINE__", "__DATE__", "__DATETIME__", "__TIME__", "__UTCTIME__",
        };

        /// <summary>Tests: includes this preprocessor took from the conditionals-only include cache.</summary>
        internal int IncludeCacheHits { get; private set; }

        /// <summary>The includes being recorded must not be cached (their result depends on more than the key).</summary>
        void MarkRecordingsUncacheable()
        {
            foreach (var recording in ActiveRecordings())
            {
                recording.Uncacheable = true;
            }
        }

        /// <summary>
        /// A copy of a define value without the lexer behind the original tokens: type, text, channel, position and a token
        /// source that only knows the file name (#if evaluation and the duplicate-define check need no more). A cache entry
        /// lives as long as the IDE, the original tokens would keep their file's char stream and token list alive.
        /// </summary>
#if !MACROCOMPILER
        static IList<XSharpToken> DetachDefine(IList<XSharpToken> tokens, Dictionary<string, ITokenSource> sources)
        {
            if (tokens == null)
            {
                return null;
            }
            var result = new List<XSharpToken>(tokens.Count);
            foreach (var token in tokens)
            {
                var name = token.SourceName ?? string.Empty;
                if (!sources.TryGetValue(name, out var source))
                {
                    source = new ListTokenSource(new List<IToken>(), name);
                    sources.Add(name, source);
                }
                var copy = new XSharpToken(Tuple.Create<ITokenSource, ICharStream>(source, null), token.Type, token.Channel, token.StartIndex, token.StopIndex)
                {
                    Text = token.Text,
                    Line = token.Line,
                    Column = token.Column,
                    FromInclude = token.FromInclude,
                };
                result.Add(copy);
            }
            return result;
        }
#endif

        KeyValuePair<string, IList<XSharpToken>>[] DetachedDefines()
        {
            var sources = new Dictionary<string, ITokenSource>(StringComparer.Ordinal);
            var result = new KeyValuePair<string, IList<XSharpToken>>[_symbolDefines.Count];
            int i = 0;
            foreach (var define in _symbolDefines)
            {
                result[i++] = new KeyValuePair<string, IList<XSharpToken>>(define.Key, DetachDefine(define.Value, sources));
            }
            return result;
        }

        /// <summary>Tests: empties the conditionals-only include cache.</summary>
        internal static void ClearIncludeCache()
        {
            s_lightIncludes.Clear();
            s_lightResults.Clear();
            Interlocked.Exchange(ref s_lightIncludeCount, 0);
            Interlocked.Exchange(ref s_lightResultCount, 0);
        }

        /// <summary>
        /// The keys added to <see cref="s_lightIncludes"/> and <see cref="s_lightResults"/> since the last clear (neither table
        /// removes single keys). ConcurrentDictionary.Count takes all locks; these only bound the tables' size, so an add racing
        /// with a clear may be missed.
        /// </summary>
        static int s_lightIncludeCount;
        static int s_lightResultCount;

        int _lightOptionsId;
        string _lightFolders;

        /// <summary>The id of the options that affect #if evaluation and include handling (option macros included).</summary>
        int LightOptionsId()
        {
            var sb = new StringBuilder();
            sb.Append(_options.VOPreprocessorBehaviour).Append('\u0001');
            sb.Append(_options.RuntimeAssemblies).Append('\u0001');
            // whether includes without their own directives are processed at all
            sb.Append(ProcessesAllIncludes || _services.HasPPIfdefs).Append('\u0001');
            if (_includePartition != null)
            {
                // the conditionals-only results are built on the include tokens of the partition (IPPLexerServices.IncludeCachePartition)
                sb.Append("partition=").Append(_includePartition).Append('\u0001');
            }
            var names = _macroDefines.Keys.Where(n => !s_volatileMacros.Contains(n)).ToArray();
            Array.Sort(names, StringComparer.OrdinalIgnoreCase);
            var probe = new XSharpToken(0);
            foreach (var name in names)
            {
                var value = _macroDefines[name](probe);
                sb.Append(name).Append('=').Append(value?.Type).Append(':').Append(value?.Text).Append('\u0002');
            }
            var fingerprint = sb.ToString();
            if (s_lightOptionIds.TryGetValue(fingerprint, out var id))
            {
                return id;
            }
            if (s_lightOptionIds.Count >= MaxLightIncludeEntries)
            {
                s_lightOptionIds.Clear();
            }
            return s_lightOptionIds.GetOrAdd(fingerprint, _ => Interlocked.Increment(ref s_lastLightOptionId));
        }

        /// <summary>The folders include files are searched in, in search order (the folder of the including file first).</summary>
        string LightFolders()
        {
            var sb = new StringBuilder();
            sb.Append(Path.GetDirectoryName(_fileName)).Append('\u0002');
            foreach (var dir in _includeDirs)
            {
                sb.Append(dir).Append('\u0002');
            }
            return sb.ToString();
        }

        /// <summary>The cache key without the include folders (see <see cref="s_lightResults"/>); the full key appends <see cref="LightFolders"/>.</summary>
        string LightIncludeKey(string name, DateTime written)
        {
            if (_lightOptionsId == 0)
            {
                _lightOptionsId = LightOptionsId();
            }
            var sb = new StringBuilder(256);
            sb.Append(name).Append('\u0001').Append(written.Ticks).Append('\u0001').Append(_files.Count).Append('\u0001');
            sb.Append(_lightOptionsId).Append('\u0001');
            var defines = _symbolDefines.Keys.ToArray();
            Array.Sort(defines, StringComparer.Ordinal);
            foreach (var define in defines)
            {
                sb.Append(define).Append('=');
                var tokens = _symbolDefines[define];
                if (tokens != null)
                {
                    foreach (var token in tokens)
                    {
                        sb.Append(token.Type).Append(':').Append(token.Text).Append('\u0003');
                    }
                }
                sb.Append('\u0002');
            }
            return sb.ToString();
        }

        IEnumerable<LightIncludeRecording> ActiveRecordings()
        {
            if (inputs?.Recording != null)
            {
                yield return inputs.Recording;
            }
            foreach (var state in _files)
            {
                if (state.Recording != null)
                {
                    yield return state.Recording;
                }
            }
        }

        bool IsOnInputStack(string name)
        {
            if (string.Equals(name, _fileName, StringComparison.OrdinalIgnoreCase) || string.Equals(name, inputs?.SourceFileName, StringComparison.OrdinalIgnoreCase))
            {
                return true;
            }
            foreach (var state in _files)
            {
                if (string.Equals(name, state.SourceFileName, StringComparison.OrdinalIgnoreCase))
                {
                    return true;
                }
            }
            return false;
        }

        /// <summary>Adds a file to <see cref="IncludedFiles"/> and, in conditionals-only mode, to the recordings of the includes being processed.</summary>
        void AddIncludedFile(string name, SourceText text, bool onDisk, DateTime written)
        {
            if (!IncludedFiles.ContainsKey(name))
            {
                IncludedFiles.Add(name, text);
            }
            if (ConditionalsOnly)
            {
                foreach (var recording in ActiveRecordings())
                {
                    recording.Nested.Add(new LightIncludedFile(name, text, onDisk, written));
                }
            }
        }

        /// <summary>
        /// Conditionals-only mode: when the cache has the result of this include for the current state, applies it (defines,
        /// included files) and returns true. Otherwise returns false with the key under which the include can be recorded.
        /// </summary>
        /// <param name="path">The include file as found (the folder combined with the name from the #include line).</param>
        /// <param name="onDisk">False for an embedded standard header.</param>
        bool TryApplyCachedInclude(string path, bool onDisk, out string key, out DateTime written)
        {
            written = onDisk ? File.GetLastWriteTimeUtc(path) : DateTime.MinValue;
            key = LightIncludeKey(path, written);
            // the name the uncached path puts into IncludedFiles: the PPIncludeFile cache is keyed by the full path that
            // FileStream.Name returns, so a path like "folder\Headers/x.xh" never hits it and is always reported in full form
            var name = path;
            if (onDisk)
            {
                var full = Path.GetFullPath(path);
                if (!string.Equals(full, path, StringComparison.OrdinalIgnoreCase))
                {
                    name = full;
                }
            }
            if (!s_lightIncludes.TryGetValue(FullLightKey(key), out var entry) || IsOnInputStack(name))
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
            _symbolDefines.Clear();
            foreach (var define in entry.Defines)
            {
                _symbolDefines[define.Key] = define.Value;
            }
            AddIncludedFile(name, entry.Text, onDisk, written);
            foreach (var nested in entry.Nested)
            {
                AddIncludedFile(nested.Name, nested.Text, nested.OnDisk, nested.Written);
            }
            IncludeCacheHits++;
            return true;
        }

        /// <summary>
        /// True when the include's tokens end with a complete line (an EOS followed only by hidden tokens). Otherwise the
        /// preprocessor reads the rest of the last line together with the next line of the including file, and the include
        /// cannot be cached on its own.
        /// </summary>
        static bool EndsWithCompleteLine(IList<IToken> tokens)
        {
            for (int i = tokens.Count - 1; i >= 0; i--)
            {
                var token = tokens[i];
                if (token.Type == XSharpLexer.EOF || token.Channel == Channel.Hidden || token.Channel == Channel.XmlDoc)
                {
                    continue;
                }
                return token.Type == XSharpLexer.EOS && token.Text != ";";
            }
            return true;
        }

        /// <summary>Stores the result of a recorded include when it left the #if/#region state as it found it.</summary>
        void FinishRecording(LightIncludeRecording recording)
        {
            if (recording.Uncacheable || _textProps != null || _regions.Count != recording.Regions || !_defStates.ToArray().SequenceEqual(recording.DefStates))
            {
                return;
            }
            if (Volatile.Read(ref s_lightIncludeCount) >= MaxLightIncludeEntries || Volatile.Read(ref s_lightResultCount) >= MaxLightIncludeEntries)
            {
                ClearIncludeCache();
            }
            var nested = recording.Nested.ToArray();
            var resultKey = new StringBuilder(recording.Key);
            foreach (var file in nested)
            {
                resultKey.Append('\u0004').Append(file.Name).Append('\u0001').Append(file.OnDisk).Append('\u0001').Append(file.Written.Ticks);
            }
            var resultKeyText = resultKey.ToString();
            LightIncludeEntry entry;
            while (!s_lightResults.TryGetValue(resultKeyText, out entry))
            {
                var created = new LightIncludeEntry(DetachedDefines(), recording.Text, nested);
                if (s_lightResults.TryAdd(resultKeyText, created))
                {
                    Interlocked.Increment(ref s_lightResultCount);
                    entry = created;
                    break;
                }
            }
            var includeKey = FullLightKey(recording.Key);
            while (!s_lightIncludes.TryAdd(includeKey, entry))
            {
                if (s_lightIncludes.TryGetValue(includeKey, out var old) && s_lightIncludes.TryUpdate(includeKey, entry, old))
                {
                    return;     // replaced an existing key: the count stays
                }
            }
            Interlocked.Increment(ref s_lightIncludeCount);
        }

        /// <param name="key">The key from <see cref="LightIncludeKey"/>.</param>
        string FullLightKey(string key) => key + "\u0004" + (_lightFolders ??= LightFolders());
        #endregion
    }
}
