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
using System.Linq;
using System.Text;
using System.Threading;
using Antlr4.Runtime;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis.CSharp;
using XSharpPreprocessor = Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax.XSharpPreprocessor;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// The outputs of the standard header for one options key (<see cref="XsHeaderCache"/>). The cache shares one instance
    /// between all callers and threads, so it is read-only: every field is set by the constructor, and the mutable define state
    /// after the header is only handed out as a copy (<see cref="CloneDefinesAfter"/>).
    /// </summary>
    internal sealed class XsHeaderInfo
    {
        internal XsHeaderInfo(ImmutableArray<string> includeFiles, bool failed = false, bool hasPragmaOptions = false,
            ImmutableArray<XsPragmaOption> pragmas = default, XsDefineState? definesAfter = null, XsLexRoute passRoute = XsLexRoute.Native,
            bool leavesBlocksOpen = false, int droppedDirectives = 0)
        {
            IncludeFiles = includeFiles;
            Failed = failed;
            HasPragmaOptions = hasPragmaOptions;
            Pragmas = pragmas;
            _definesAfter = definesAfter;
            PassRoute = passRoute;
            LeavesBlocksOpen = leavesBlocksOpen;
            DroppedDirectives = droppedDirectives;
        }

        /// <summary>
        /// The broken directive lines the native evaluation of the header and its includes dropped (traced, never a
        /// document diagnostic); a file that takes the header adds them to its <see cref="XsFileLex.DroppedDirectives"/>.
        /// </summary>
        internal readonly int DroppedDirectives;

        /// <summary>A failed run: no include files, nothing else.</summary>
        internal static XsHeaderInfo FailedRun() => new XsHeaderInfo(ImmutableArray<string>.Empty, failed: true);

        /// <summary>The files the header run included (ordinal order), as <c>XsTokenAdapter.LexFile</c> lists them for a file
        /// without directives in the same folder; empty when the run failed.</summary>
        internal readonly ImmutableArray<string> IncludeFiles;

        /// <summary>True when the preprocessor threw during the header run (or the native evaluation threw).</summary>
        internal readonly bool Failed;

        /// <summary>
        /// The header has <c>#pragma options</c>: <see cref="XsHeaderCache.AntlrProbe"/> collected one, or (native evaluation) a
        /// processed header file has a <c>#pragma</c> other than <c>warning(s)</c> (<see cref="XsPpFlags.PragmaOptions"/>,
        /// conservative). A file with this header takes today's path unless <see cref="Pragmas"/> has the collected list.
        /// </summary>
        internal readonly bool HasPragmaOptions;

        /// <summary>
        /// The pragma options of the header and its includes in the preprocessor's order, when the header was
        /// evaluated natively to its end; a file's memvar table starts with them (the preprocessor processes the header first). A
        /// default array when the native evaluation stopped (the ANTLR probe run's list may miss a cached include's pragmas): with
        /// <see cref="HasPragmaOptions"/> a file then takes today's path (<see cref="XsLexRoute.AntlrHeaderPragma"/>). Shared with
        /// the rest of this instance between folders: the list follows from the texts of the files the probes cover.
        /// </summary>
        internal readonly ImmutableArray<XsPragmaOption> Pragmas;

        /// <summary>
        /// The define state after the header; null when the header was not evaluated natively (<see cref="PassRoute"/>)
        /// or failed. Shared and mutable: never handed out, only copied (<see cref="CloneDefinesAfter"/>).
        /// </summary>
        private readonly XsDefineState? _definesAfter;

        /// <summary>True when the header has a define state after it (<see cref="CloneDefinesAfter"/> is not null).</summary>
        internal bool HasDefinesAfter => _definesAfter != null;

        /// <summary>
        /// A copy of the define state after the header: the start state of a file's native conditionals pass (one copy per file);
        /// null when the header was not evaluated natively (<see cref="PassRoute"/>) or failed.
        /// </summary>
        internal XsDefineState? CloneDefinesAfter() => _definesAfter?.Clone();

        /// <summary>
        /// <see cref="XsLexRoute.Native"/>, or the reason the native evaluation of the header stopped: a file that needs the
        /// conditionals pass then takes today's path with this route (a file without conditionals does not need the defines).
        /// Meaningful only without a define state (<see cref="HasDefinesAfter"/> false); Native (the default) without one (only a
        /// hand-built header) starts the pass from <see cref="XsDefineState.Initial"/>.
        /// </summary>
        internal readonly XsLexRoute PassRoute;

        /// <summary>
        /// The header leaves <c>#if</c> blocks open: they go on into every file, so every file with this header takes today's path
        /// (<see cref="XsLexRoute.AntlrIncludeText"/>).
        /// </summary>
        internal readonly bool LeavesBlocksOpen;
    }

    /// <summary>
    /// The standard header's outputs (include-file list, <c>#pragma options</c>, failure, the define state after it) per options key:
    /// a native file takes them from here instead of running the preprocessor itself. One run evaluates the
    /// header natively (<see cref="XsNativeIncludes"/>, falling back to the ANTLR probe run
    /// <see cref="AntlrProbe"/> where the pass stops) for a probe file in the folder of the file, so the header resolves its
    /// includes exactly as for the file.
    /// </summary>
    /// <remarks>
    /// An entry keeps its probes: the standard header's name and every <c>#include</c> name in the files the run included, with
    /// the file that holds it (a superset of what the run tried: also names in inactive branches). At most every
    /// <see cref="XsUdcRuleSets.CheckIntervalMs"/> (<see cref="XsUdcRuleSets.NowMs"/>, the UDC rule sets' clock), <see cref="Get"/>
    /// resolves the probes again as the preprocessor would (<see cref="XsUdcRuleSets.ProbeSignature"/>: full path, write time and
    /// length, embedded, or missing); a header that changed, vanished, appeared or is shadowed by a file in the folder or an
    /// earlier include path gives another signature, and the header runs again. A failed run is kept for the same interval.
    /// <para>
    /// Folders share runs: a successful run is also kept per options key without the folder, under its probes and
    /// their signature. A folder without an entry (or whose entry no longer resolves alike) first resolves those probes from its own
    /// folder; when they resolve to the same files (full path, write time and length, embedded, or missing) it takes that result
    /// instead of running the header: the run would include the same files with the same text. This is the rule the UDC rule sets
    /// use to share header layers between folders (<see cref="XsUdcRuleSets.HeaderKey"/>). A failed run is never shared. The include
    /// names of an included file are lexed once per file text (embedded name, or full path, write time and length) and options key.
    /// Only results of runs that started after the cache's latest <c>XSharpPreprocessor.ClearIncludeCache()</c> are shared: an
    /// older run may have replayed the preprocessor's include cache with a nested resolution the clear was there to drop.
    /// Accepted: a header whose <c>#if</c> uses a position macro (<c>__FILE__</c>, <c>__MODULE__</c>, ...) is shared all the same,
    /// as the UDC rule sets do; with more than 256 signatures per probe list (e.g. folders with their own <c>CustomDefs.xh</c>) the
    /// table is emptied and new folders run again.
    /// </para>
    /// </remarks>
    internal static class XsHeaderCache
    {
        private sealed class Entry
        {
            internal Entry(XsHeaderInfo info, XsUdcRuleSets.Probe[] probes, string signature, long checkedAt, int epoch)
            {
                Info = info;
                Probes = probes;
                Signature = signature;
                CheckedAt = checkedAt;
                Epoch = epoch;
            }

            internal readonly XsHeaderInfo Info;
            internal readonly XsUdcRuleSets.Probe[] Probes;
            internal readonly string Signature;

            /// <summary>The <see cref="s_epoch"/> at the start of the run that produced <see cref="Info"/>.</summary>
            internal readonly int Epoch;

            /// <summary>When the probes were resolved last (or the header ran), <see cref="XsUdcRuleSets.NowMs"/>.</summary>
            internal long CheckedAt;
        }

        /// <summary>The successful runs of one probe list for one options key without the folder, per probe signature.</summary>
        private sealed class ProbeSet
        {
            internal ProbeSet(XsUdcRuleSets.Probe[] probes)
            {
                Probes = probes;
            }

            internal readonly XsUdcRuleSets.Probe[] Probes;
            internal readonly ConcurrentDictionary<string, Entry> BySignature = new ConcurrentDictionary<string, Entry>(StringComparer.Ordinal);
        }

        /// <summary>
        /// The number of <c>XSharpPreprocessor.ClearIncludeCache()</c> calls of this cache, bumped after each clear: a run that read
        /// the current value at its start began after the latest clear.
        /// </summary>
        private static int s_epoch;

        /// <summary>The name of the probe file the header runs for; never in an include list.</summary>
        internal const string ProbeFileName = "xs-header-probe.prg";

        private const int MaxProbeSets = 16;
        private const int MaxSignatures = 256;
        private const int MaxIncludeNameEntries = 1024;

        private static readonly ConcurrentDictionary<string, Entry> s_entries = new ConcurrentDictionary<string, Entry>(StringComparer.Ordinal);

        /// <summary>Per options key without the folder (<see cref="OptionsKey"/>) the probe lists of its successful runs.</summary>
        private static readonly ConcurrentDictionary<string, ProbeSet[]> s_shared = new ConcurrentDictionary<string, ProbeSet[]>(StringComparer.Ordinal);

        /// <summary>The include names per included file, its text identity (<see cref="TextIdentityOf"/>) and options key.</summary>
        private static readonly ConcurrentDictionary<string, XsUdcRuleSets.Probe[]> s_includeNames = new ConcurrentDictionary<string, XsUdcRuleSets.Probe[]>(StringComparer.Ordinal);

        private static int s_runs;
        private static int s_includeNameLexes;
        private static int s_includeNamesRecorded;
        private static long s_runTicks;
        private static long s_includeNameTicks;

        // the lexer and arrays of the native include names, per thread
        [ThreadStatic] private static XsNativeLexer? t_lexer;
        [ThreadStatic] private static XsNativeTokens? t_tokens;

        /// <summary>
        /// Test hook: called with the probe path at the start of the native header evaluation; a test makes it throw to mark the key
        /// failed. Thread-static; the test resets it.
        /// </summary>
        [ThreadStatic]
        internal static Action<string>? EvaluationFailureHook;

        /// <summary>
        /// Test hook: called with the probe path after the header run and before its probe signature is taken; a test writes a header
        /// there to model a save during the run. Thread-static; the test resets it.
        /// </summary>
        [ThreadStatic]
        internal static Action<string>? AfterEvaluationHook;

        /// <summary>
        /// The signature of an entry whose run may have read an older text of a probe file than the signature would record (a file
        /// written during the run): no probe signature equals it (a resolution never has a NUL), so the next check after
        /// <see cref="XsUdcRuleSets.CheckIntervalMs"/> runs the header again; such an entry is not shared.
        /// </summary>
        private const string UnsettledSignature = "\u0000unsettled";

        /// <summary>
        /// How much earlier than the run's start a file's write time still counts as written during the run (<see cref="Run"/>):
        /// 2 s. A file saved that shortly before a first run costs one more run after the check interval.
        /// </summary>
        private const long WriteTimeSlackTicks = 2 * TimeSpan.TicksPerSecond;

        /// <summary>
        /// Every <see cref="CompilerOption"/> flag (not None, not All), ascending, aliases once: <see cref="KeyOf"/> has one bit per
        /// value of <c>HasOption2(o, null, null)</c> (the option macros of initStdDefines read them).
        /// </summary>
        private static readonly CompilerOption[] s_options = Enum.GetValues(typeof(CompilerOption)).Cast<CompilerOption>()
            .Where(o => o != CompilerOption.None && o != CompilerOption.All).Distinct().OrderBy(o => (long)o).ToArray();

        /// <summary>The number of header runs since the last <see cref="Clear"/>; tests.</summary>
        internal static int Runs => Volatile.Read(ref s_runs);

        /// <summary>The number of included files lexed for their include names since the last <see cref="Clear"/>; tests.</summary>
        internal static int IncludeNameLexes => Volatile.Read(ref s_includeNameLexes);

        /// <summary>
        /// The number of included files whose include names were taken from the header evaluation that lexed them since the
        /// last <see cref="Clear"/>; tests.
        /// </summary>
        internal static int IncludeNamesRecorded => Volatile.Read(ref s_includeNamesRecorded);

        /// <summary>
        /// Diagnostics: the milliseconds of the header runs (<see cref="Run"/>: the evaluation, the include names and the
        /// probe signature) so far, process wide; not reset by <see cref="Clear"/>.
        /// </summary>
        internal static double RunMilliseconds => Volatile.Read(ref s_runTicks) * 1000.0 / System.Diagnostics.Stopwatch.Frequency;

        /// <summary>
        /// Diagnostics: the milliseconds of <see cref="AddIncludeNames(string, string, CSharpParseOptions, XsLexerKind, List{XsUdcRuleSets.Probe})"/> so far (a part of <see cref="RunMilliseconds"/> for the
        /// cache's calls), process wide; not reset by <see cref="Clear"/>.
        /// </summary>
        internal static double IncludeNameMilliseconds => Volatile.Read(ref s_includeNameTicks) * 1000.0 / System.Diagnostics.Stopwatch.Frequency;

        /// <summary>Empties the cache and resets <see cref="Runs"/>, <see cref="IncludeNameLexes"/> and <see cref="IncludeNamesRecorded"/>; tests.</summary>
        internal static void Clear()
        {
            s_entries.Clear();
            s_shared.Clear();
            s_includeNames.Clear();
            Interlocked.Exchange(ref s_runs, 0);
            Interlocked.Exchange(ref s_includeNameLexes, 0);
            Interlocked.Exchange(ref s_includeNamesRecorded, 0);
        }

        /// <summary>
        /// The header outputs for <paramref name="options"/> and the folder of <paramref name="preprocessorFileName"/>, from the cache
        /// while its probes resolve as at the run (checked at most every <see cref="XsUdcRuleSets.CheckIntervalMs"/>). A concurrent
        /// double run for one key is allowed (the last one wins).
        /// </summary>
        /// <param name="preprocessorFileName">The file name the file is lexed with (<c>XsTokenAdapter.PreprocessorFileName</c>); empty
        /// is taken as <c>XsTokenAdapter.NoFileName</c>.</param>
        internal static XsHeaderInfo Get(CSharpParseOptions options, string preprocessorFileName)
        {
            string key;
            string optionsKey;
            string folder;
            try
            {
                folder = FolderOf(preprocessorFileName);
                optionsKey = OptionsKey(options);
                key = optionsKey + folder;
            }
            catch (Exception e) when (e is ArgumentException or PathTooLongException or NotSupportedException)
            {
                // .NET Framework: a path with invalid characters; the file's own preprocessor run fails the same way
                return XsHeaderInfo.FailedRun();
            }
            var probePath = Path.Combine(folder, ProbeFileName);
            long now = XsUdcRuleSets.NowMs;
            XsUdcRuleSets.Probe[]? knownProbes = null;
            string? knownSignature = null;
            if (s_entries.TryGetValue(key, out var entry))
            {
                if (now - Volatile.Read(ref entry.CheckedAt) < XsUdcRuleSets.CheckIntervalMs)
                {
                    return entry.Info;
                }
                if (!entry.Info.Failed)
                {
                    knownProbes = entry.Probes;
                    knownSignature = XsUdcRuleSets.ProbeSignature(options, probePath, entry.Probes);
                    if (string.Equals(knownSignature, entry.Signature, StringComparison.Ordinal))
                    {
                        Interlocked.Exchange(ref entry.CheckedAt, now);
                        return entry.Info;
                    }
                    // The preprocessor's conditionals-only include cache only re-checks the write times of the files it found: it
                    // would replay the standard header with its old nested resolution (a CustomDefs.xh that appeared in the folder
                    // stays unseen) for this run and for today's path. A probe resolves differently: empty it (rare: a header
                    // appeared, vanished, changed or is shadowed). Runs that started before are no longer shared (s_epoch).
                    // The native include cache re-checks only write times as well: emptied with it.
                    XSharpPreprocessor.ClearIncludeCache();
                    XsNativeIncludes.ClearCache();
                    Interlocked.Increment(ref s_epoch);
                }
            }
            if (TryShare(options, optionsKey, probePath, now, knownProbes, knownSignature, out var shared))
            {
                s_entries[key] = shared;
                return shared.Info;
            }
            entry = Run(options, optionsKey, probePath, now, knownProbes, knownSignature);
            s_entries[key] = entry;
            if (!ReferenceEquals(entry.Signature, UnsettledSignature))
            {
                Publish(optionsKey, entry);
            }
            return entry.Info;
        }

        /// <summary>
        /// A successful run of the same options key (without the folder) whose probes resolve from the folder of
        /// <paramref name="probePath"/> to the same files as at that run, as an entry for this folder; only a run that started after
        /// the latest include-cache clear (<see cref="s_epoch"/>). <paramref name="knownSignature"/>: the signature of
        /// <paramref name="knownProbes"/> from this folder when the caller has just resolved it.
        /// </summary>
        private static bool TryShare(CSharpParseOptions options, string optionsKey, string probePath, long now,
            XsUdcRuleSets.Probe[]? knownProbes, string? knownSignature, out Entry entry)
        {
            if (s_shared.TryGetValue(optionsKey, out var sets))
            {
                int epoch = Volatile.Read(ref s_epoch);
                foreach (var set in sets)
                {
                    var signature = knownSignature != null && knownProbes != null && set.Probes.SequenceEqual(knownProbes)
                        ? knownSignature
                        : XsUdcRuleSets.ProbeSignature(options, probePath, set.Probes);
                    if (set.BySignature.TryGetValue(signature, out var run) && run.Epoch >= epoch)
                    {
                        entry = new Entry(run.Info, set.Probes, signature, now, run.Epoch);
                        return true;
                    }
                }
            }
            entry = null!;
            return false;
        }

        /// <summary>Keeps a successful run for <see cref="TryShare"/>.</summary>
        private static void Publish(string optionsKey, Entry entry)
        {
            if (entry.Info.Failed)
            {
                return;
            }
            ProbeSet? set = null;
            while (true)
            {
                var known = s_shared.TryGetValue(optionsKey, out var old) ? old : null;
                set = known?.FirstOrDefault(s => s.Probes.SequenceEqual(entry.Probes));
                if (set != null)
                {
                    break;
                }
                set = new ProbeSet(entry.Probes);
                ProbeSet[] sets = known == null || known.Length >= MaxProbeSets ? new[] { set } : known.Concat(new[] { set }).ToArray();
                if (known == null ? s_shared.TryAdd(optionsKey, sets) : s_shared.TryUpdate(optionsKey, sets, known))
                {
                    break;
                }
            }
            if (set.BySignature.Count >= MaxSignatures)
            {
                set.BySignature.Clear();
            }
            set.BySignature[entry.Signature] = entry;
        }

        /// <summary>
        /// False when the preprocessor cannot take the folder of <paramref name="preprocessorFileName"/> (on .NET Framework: a path
        /// with invalid characters): the folder lookup of <see cref="Get"/> fails the same way, and so would the file's own
        /// preprocessor run.
        /// </summary>
        internal static bool PathUsable(string preprocessorFileName)
        {
            try
            {
                FolderOf(preprocessorFileName);
                return true;
            }
            catch (Exception e) when (e is ArgumentException or PathTooLongException or NotSupportedException)
            {
                return false;
            }
        }

        /// <summary>The cache key of <paramref name="options"/> and the folder of <paramref name="preprocessorFileName"/>.</summary>
        internal static string KeyOf(CSharpParseOptions options, string preprocessorFileName)
            => OptionsKey(options) + FolderOf(preprocessorFileName);

        // the preprocessor searches the file's folder first (ProcessIncludeFile)
        private static string FolderOf(string preprocessorFileName)
            => Path.GetDirectoryName(XsTokenAdapter.PreprocessorFileName(preprocessorFileName)) ?? "";

        /// <summary>
        /// What the header run reads from the options: Dialect, MacroScript, NoStdDef, StdDefs, IncludePaths, the preprocessor
        /// symbols (defines; DEBUG / NDEBUG decide __DEBUG__), one bit per CompilerOption (the option macros, e.g. __MEMVAR__, and
        /// vo8 = VOPreprocessorBehaviour), and the other properties initStdDefines, ProcessIncludeFile and the lexer read: ArrayZero
        /// (__ARRAYBASE__), ClrVersion (__CLR2__ / __CLR4__ / __CLRVERSION__), RuntimeAssemblies (XSharpRuntime = __XSHARP_RT__, the
        /// obsolete include files), VOPreprocessorBehaviour (define comparer), ParseLevel (whether includes are processed),
        /// ModernSyntax (the lexer's old-style comments). Not in the key: __DATE__ / __TIME__ / __DATETIME__ / __UTCTIME__ (they
        /// change by the second) and the process-wide __SYSDIR__ / __WINDIR__ / __VERSION__. The folder is not in it: the cache key
        /// is this key followed by the folder (<see cref="KeyOf"/>).
        /// </summary>
        internal static string OptionsKey(CSharpParseOptions options)
        {
            var sb = new StringBuilder(256);
            sb.Append(options.Dialect).Append('\u0001');
            sb.Append(options.MacroScript).Append('\u0001');
            sb.Append(options.NoStdDef).Append('\u0001');
            sb.Append(options.StdDefs).Append('\u0001');
            sb.Append(string.Join("|", options.IncludePaths)).Append('\u0001');
            var symbols = options.PreprocessorSymbolNames.ToArray();
            Array.Sort(symbols, StringComparer.Ordinal);
            sb.Append(string.Join("|", symbols)).Append('\u0001');
            foreach (var o in s_options)
            {
                sb.Append(options.HasOption2(o, null!, null!) ? '1' : '0');
            }
            sb.Append('\u0001');
            sb.Append(options.ArrayZero).Append('\u0001');
            sb.Append(options.ClrVersion).Append('\u0001');
            sb.Append(options.RuntimeAssemblies).Append('\u0001');
            sb.Append(options.VOPreprocessorBehaviour).Append('\u0001');
            sb.Append(options.ParseLevel).Append('\u0001');
            sb.Append(options.ModernSyntax).Append('\u0001');
            return sb.ToString();
        }

        /// <summary>
        /// Runs the header and pairs its result with a probe signature that is not newer than the texts the run read,
        /// so a header written during the run is not stored as current: when the run's probes are
        /// <paramref name="knownProbes"/>, the signature is <paramref name="knownSignature"/>, taken before the run; otherwise (a
        /// first run, or other probes) the signature is taken after the run and checked against what the run read: when a file the
        /// native evaluation processed has another write time now than the text it read (<see cref="XsNativeIncludes.WrittenSinceRead"/>),
        /// or, after the ANTLR probe fallback (which records no write times), when a file the signature resolves was written
        /// at or after the run's start (less <see cref="WriteTimeSlackTicks"/>), the entry gets <see cref="UnsettledSignature"/> and
        /// runs again after the check interval. Accepted: a file that appears during the run with an older write time (a copy
        /// that keeps it), or a write within the same file-system clock tick as the read, is not noticed.
        /// </summary>
        private static Entry Run(CSharpParseOptions options, string optionsKey, string probePath, long now,
            XsUdcRuleSets.Probe[]? knownProbes, string? knownSignature)
        {
            long timer = System.Diagnostics.Stopwatch.GetTimestamp();
            try
            {
                return RunCore(options, optionsKey, probePath, now, knownProbes, knownSignature);
            }
            finally
            {
                Interlocked.Add(ref s_runTicks, System.Diagnostics.Stopwatch.GetTimestamp() - timer);
            }
        }

        private static Entry RunCore(CSharpParseOptions options, string optionsKey, string probePath, long now,
            XsUdcRuleSets.Probe[]? knownProbes, string? knownSignature)
        {
            Interlocked.Increment(ref s_runs);
            int epoch = Volatile.Read(ref s_epoch);
            // a file's write time comes from a coarser clock than DateTime.UtcNow (the system tick, 2 s on FAT and some shares): a
            // write during the run can carry a time a little before its start, so the fence starts that much earlier
            long startTicks = DateTime.UtcNow.Ticks - WriteTimeSlackTicks;
            var info = Evaluate(options, probePath, out var read);
            AfterEvaluationHook?.Invoke(probePath);
            if (info.Failed)
            {
                return new Entry(info, Array.Empty<XsUdcRuleSets.Probe>(), "", now, epoch);
            }
            var probes = ProbesOf(options, optionsKey, info.IncludeFiles, read);
            if (knownSignature != null && knownProbes != null && probes.SequenceEqual(knownProbes))
            {
                return new Entry(info, probes, knownSignature, now, epoch);
            }
            var signature = XsUdcRuleSets.ProbeSignature(options, probePath, probes);
            // after the signature: a write before it shows here, a later one makes the stored signature older than the file
            bool unsettled = read != null ? read.WrittenSinceRead() : WrittenSince(signature, startTicks);
            return new Entry(info, probes, unsettled ? UnsettledSignature : signature, now, epoch);
        }

        /// <summary>
        /// True when a file of <paramref name="signature"/> (resolutions <c>full path|write ticks|length</c>, see
        /// <see cref="XsUdcRuleSets.Resolve"/>) was written at or after <paramref name="ticks"/> (UTC).
        /// </summary>
        private static bool WrittenSince(string signature, long ticks)
        {
            foreach (var resolution in signature.Split('\t'))
            {
                var parts = resolution.Split('|');
                if (parts.Length == 3 && long.TryParse(parts[1], System.Globalization.NumberStyles.None, System.Globalization.CultureInfo.InvariantCulture, out var written)
                    && written >= ticks)
                {
                    return true;
                }
            }
            return false;
        }

        /// <summary>
        /// The preprocessor includes the standard header when <c>NoStdDef</c> is off or <c>StdDefs</c> names one (initStdDefines);
        /// with <c>NoStdDef</c> only for a file it runs for (one with directives or macros).
        /// </summary>
        internal static bool HasHeader(CSharpParseOptions options) => !options.NoStdDef || !string.IsNullOrEmpty(options.StdDefs);

        /// <summary>The standard header's name: <c>StdDefs</c>, or <c>XSharpDefs.xh</c> (initStdDefines).</summary>
        internal static string HeaderName(CSharpParseOptions options)
            => string.IsNullOrWhiteSpace(options.StdDefs) ? global::XSharp.Constants.StandardHeaderFile : options.StdDefs;

        /// <summary>
        /// The native header run: the include of <see cref="HeaderName"/> into an empty probe file
        /// (initStdDefines: <c>ProcessIncludeFile(StdDefs, null)</c>) with <see cref="XsNativeIncludes"/>, from
        /// <see cref="XsDefineState.Initial"/>. Its define state is the info's (<see cref="XsHeaderInfo.CloneDefinesAfter"/>). When the pass stops
        /// (an <c>#if</c> it does not evaluate, a <c>#text</c> line, ...) the include list and the failure come from
        /// <see cref="AntlrProbe"/> (the ANTLR probe run) and<see cref="XsHeaderInfo.PassRoute"/> says why; when the header leaves
        /// <c>#if</c> blocks open, <see cref="XsHeaderInfo.LeavesBlocksOpen"/>. A processed file with a <c>#pragma</c> other than
        /// <c>warning(s)</c> sets <see cref="XsHeaderInfo.HasPragmaOptions"/>; the pragma options a complete native evaluation
        /// collected are <see cref="XsHeaderInfo.Pragmas"/>. An exception marks the result failed.
        /// </summary>
        /// <param name="read">The include handler of a complete native evaluation (the files it read, <see cref="Run"/>); null
        /// after the ANTLR probe fallback or a failure.</param>
        private static XsHeaderInfo Evaluate(CSharpParseOptions options, string probePath, out XsNativeIncludes? read)
        {
            read = null;
            try
            {
                EvaluationFailureHook?.Invoke(probePath);
                var state = XsDefineState.Initial(options, probePath);
                var includes = new XsNativeIncludes(options, probePath);
                // the include names of the files it lexes, for the probes (ProbesOf), so they are not lexed again
                includes.RecordIncludeNames();
                var conditions = new XsPpConditions();
                var route = includes.Include(HeaderName(options), -1, state, conditions);
                if (includes.Directives.Problem == XsDirectiveErrorKind.IncludePathInvalid)
                {
                    // a header name the preprocessor throws on (.NET Framework) is dropped like a broken line: nothing is included
                    includes.Directives.Dropped++;
                }
                if (route != XsLexRoute.Native)
                {
                    var probe = Probe(options, probePath, XsLexerKind.Native);
                    // what the native pass saw before it stopped counts too (the probe can replay a cached include without its pragmas)
                    return new XsHeaderInfo(probe.IncludeFiles, probe.Failed, probe.HasPragmaOptions || includes.PragmaOptions, passRoute: route);
                }
                bool open = conditions.Count != 0;
                read = includes;
                int dropped = includes.Directives.Dropped;
                if (dropped > 0)
                {
                    // there is no document line for the header's broken lines; they are dropped and traced, and
                    // the header applies (today's preprocessor throws and the header fails as a whole)
                    System.Diagnostics.Trace.TraceWarning("XsHeaderCache: the standard header '{0}' for '{1}' has {2} invalid directive line(s), ignored{3}",
                        HeaderName(options), probePath, dropped,
                        includes.Directives.Pending != 0 ? " (the first active one at line " + includes.Directives.Pending + ")" : "");
                }
                return new XsHeaderInfo(includes.SortedFiles(),
                    hasPragmaOptions: includes.PragmaOptions,
                    pragmas: ImmutableArray.CreateRange(includes.Pragmas),
                    definesAfter: open ? null : state,
                    passRoute: open ? XsLexRoute.AntlrIncludeText : XsLexRoute.Native,
                    leavesBlocksOpen: open,
                    droppedDirectives: dropped);
            }
            catch (Exception e)
            {
                System.Diagnostics.Trace.TraceWarning("XsHeaderCache: the native header evaluation failed for '{0}': {1}", probePath, e);
                return XsHeaderInfo.FailedRun();
            }
        }

        /// <summary>
        /// The ANTLR probe header run (tests; the fallback of <see cref="Evaluate"/>): <c>XsTokenAdapter.LexFileTokens</c> of an empty
        /// text as a probe file in the folder of <paramref name="preprocessorFileName"/> (with <c>NoStdDef</c> a region, so that the
        /// preprocessor runs and includes <c>StdDefs</c>); no define state (<see cref="XsHeaderInfo.HasDefinesAfter"/> false).
        /// </summary>
        internal static XsHeaderInfo AntlrProbe(CSharpParseOptions options, string preprocessorFileName)
            => Probe(options, Path.Combine(FolderOf(preprocessorFileName), ProbeFileName), XsLexerKind.Native);

        /// <summary>
        /// The ANTLR probe run of <see cref="AntlrProbe"/> at <paramref name="probePath"/>. <paramref name="lexer"/> lexes the probe text: the
        /// cache passes <see cref="XsLexerKind.Native"/> (its tokens with today's preprocessor run,
        /// <see cref="XsTokenAdapter.LexFileTokens(XsAntlrInput, CSharpParseOptions, string, bool, out ImmutableArray{string}, out bool, out int, out IList{PragmaOption}, List{ParseErrorData}, XsNativeLexerServices)"/>),
        /// the parity checks both.
        /// </summary>
        internal static XsHeaderInfo Probe(CSharpParseOptions options, string probePath, XsLexerKind lexer)
        {
            var text = options.NoStdDef ? "#region\r\n#endregion\r\n" : string.Empty;
            ImmutableArray<string> includes;
            bool failed;
            IList<PragmaOption> pragmas;
            if (lexer == XsLexerKind.Native)
            {
                var input = XsAntlrTokens.Produce(text, XsTokenAdapter.PreprocessorFileName(probePath), options);
                XsTokenAdapter.LexFileTokens(input, options, probePath, conditionalsOnly: true, out includes, out failed, out _, out pragmas);
            }
            else
            {
                XsTokenAdapter.LexFileTokens(text, options, probePath, conditionalsOnly: true, out includes, out failed, out _, out pragmas);
            }
            return new XsHeaderInfo(includes, failed, hasPragmaOptions: pragmas.Count > 0);
        }

        /// <summary>
        /// The standard header's name (when the run has one) and every <c>#include "name"</c> in the included files, with the file
        /// that holds it: on disk for a rooted name, otherwise the embedded header of that name. <paramref name="read"/>: the include
        /// handler of the native evaluation, whose recorded names are taken for the files it lexed; null after the ANTLR probe
        /// fallback.
        /// </summary>
        private static XsUdcRuleSets.Probe[] ProbesOf(CSharpParseOptions options, string optionsKey, ImmutableArray<string> includes, XsNativeIncludes? read)
        {
            var probes = new List<XsUdcRuleSets.Probe>();
            if (HasHeader(options))
            {
                probes.Add(new XsUdcRuleSets.Probe(HeaderName(options), null));
            }
            foreach (var file in includes)
            {
                foreach (var probe in IncludeNamesOf(file, options, optionsKey, read))
                {
                    if (!probes.Contains(probe))
                    {
                        probes.Add(probe);
                    }
                }
            }
            return probes.ToArray();
        }

        /// <summary>
        /// The include names in <paramref name="file"/> (<see cref="AddIncludeNames(string, string, CSharpParseOptions, XsLexerKind, List{XsUdcRuleSets.Probe})"/>),
        /// lexed once per text identity and options key; empty when the file is gone. A file the header evaluation
        /// <paramref name="read"/> lexed with the write time it still has is not lexed again, its recorded names are taken.
        /// </summary>
        private static XsUdcRuleSets.Probe[] IncludeNamesOf(string file, CSharpParseOptions options, string optionsKey, XsNativeIncludes? read)
        {
            var identity = TextIdentityOf(file, out long writeTicks);
            if (identity == null)
            {
                return Array.Empty<XsUdcRuleSets.Probe>();
            }
            var key = file + "\u0002" + identity + "\u0002" + optionsKey;
            if (s_includeNames.TryGetValue(key, out var known))
            {
                return known;
            }
            XsUdcRuleSets.Probe[] result;
            if (read != null && read.TryGetIncludeNames(file, writeTicks, out result))
            {
                Interlocked.Increment(ref s_includeNamesRecorded);
            }
            else
            {
                var text = TextOf(file);
                if (text == null)
                {
                    return Array.Empty<XsUdcRuleSets.Probe>();
                }
                var names = new List<XsUdcRuleSets.Probe>();
                AddIncludeNames(text, file, options, XsLexerKind.Native, names);
                result = names.ToArray();
            }
            // a file written while it was read: its names are not kept under either identity
            if (string.Equals(TextIdentityOf(file, out _), identity, StringComparison.Ordinal))
            {
                if (s_includeNames.Count >= MaxIncludeNameEntries)
                {
                    s_includeNames.Clear();
                }
                s_includeNames[key] = result;
            }
            return result;
        }

        /// <summary>
        /// What decides the text of an included file: <c>embedded:&lt;base name&gt;</c> for an embedded header, the last write time and
        /// length of a file on disk; null when the file is gone or its path is unusable. <paramref name="writeTicks"/>: the last write
        /// time (UTC ticks) of a file on disk, otherwise 0.
        /// </summary>
        private static string? TextIdentityOf(string file, out long writeTicks)
        {
            writeTicks = 0;
            try
            {
                if (!Path.IsPathRooted(file))
                {
                    return "embedded:" + Path.GetFileNameWithoutExtension(file).ToLowerInvariant();
                }
                var info = new FileInfo(file);
                if (!info.Exists)
                {
                    return null;
                }
                writeTicks = info.LastWriteTimeUtc.Ticks;
                return writeTicks + "|" + info.Length;
            }
            catch (Exception e) when (e is IOException or UnauthorizedAccessException or ArgumentException or NotSupportedException)
            {
                return null;
            }
        }

        private static string? TextOf(string file)
        {
            try
            {
                return Path.IsPathRooted(file)
                    ? File.ReadAllText(file)
                    : XSharpPreprocessor.GetEmbeddedHeader(Path.GetFileNameWithoutExtension(file).ToLowerInvariant());
            }
            catch (Exception e) when (e is IOException or UnauthorizedAccessException or ArgumentException or NotSupportedException)
            {
                // gone since the run: the probe of the name that found it notices
                return null;
            }
        }

        /// <summary>
        /// Adds the include names of <paramref name="text"/> as doIncludeDirective reads them: <c>#include</c> and the next default or
        /// preprocessor channel token, a string. <paramref name="lexer"/> lexes the text; the cache passes <see cref="XsLexerKind.Native"/>
        /// (the header cache serves only the native path), the parity checks both. <see cref="XsLexerKind.Antlr"/> reads the
        /// tokens of <see cref="XsAntlrTokens.Tokens"/>; <see cref="XsLexerKind.Native"/> reads the native arrays and makes the
        /// text of the name's string token only (<see cref="XsAntlrTokens.StringText"/>, as the producer), without producing tokens.
        /// </summary>
        internal static void AddIncludeNames(string text, string includer, CSharpParseOptions options, XsLexerKind lexer, List<XsUdcRuleSets.Probe> probes)
        {
            Interlocked.Increment(ref s_includeNameLexes);
            long start = System.Diagnostics.Stopwatch.GetTimestamp();
            try
            {
                if (lexer == XsLexerKind.Native)
                {
                    AddNativeIncludeNames(text, includer, options, probes);
                    return;
                }
                var tokens = XsAntlrTokens.Tokens(lexer, XsAntlrLexSite.HeaderIncludeNames, text, includer, options);
                for (int i = 0; i < tokens.Count; i++)
                {
                    if (tokens[i].Type != XSharpLexer.PP_INCLUDE)
                    {
                        continue;
                    }
                    for (int j = i + 1; j < tokens.Count; j++)
                    {
                        var t = tokens[j];
                        if (t.Channel != TokenConstants.DefaultChannel && t.Channel != XSharpLexer.PREPROCESSORCHANNEL)
                        {
                            continue;
                        }
                        if (t.Type == XSharpLexer.STRING_CONST && t.Text.Length >= 2)
                        {
                            AddProbe(t.Text, includer, probes);
                        }
                        break;
                    }
                }
            }
            finally
            {
                Interlocked.Add(ref s_includeNameTicks, System.Diagnostics.Stopwatch.GetTimestamp() - start);
            }
        }

        /// <summary>
        /// <see cref="AddIncludeNames(string, string, CSharpParseOptions, XsLexerKind, List{XsUdcRuleSets.Probe})"/> on the native arrays: the same tokens as the producer's (one per array entry, the EOF token,
        /// which is no string, aside), so the same names.
        /// </summary>
        private static void AddNativeIncludeNames(string text, string includer, CSharpParseOptions options, List<XsUdcRuleSets.Probe> probes)
        {
            // the lexer and arrays of this class, per thread: not those of XsNativeLexer.LexThread, which XsLex.File may still hold
            var lexer = t_lexer ??= new XsNativeLexer();
            var tokens = t_tokens ??= new XsNativeTokens();
            lexer.Lex(text, options, tokens);
            AddIncludeNames(text, tokens, includer, options, probes);
        }

        /// <summary>
        /// The include names of <paramref name="text"/> from its native arrays <paramref name="tokens"/> (lexed with
        /// <paramref name="options"/>): <see cref="AddIncludeNames(string, string, CSharpParseOptions, XsLexerKind, List{XsUdcRuleSets.Probe})"/>
        /// without the lex. <see cref="XsNativeIncludes"/> calls it for the files a header evaluation lexes.
        /// </summary>
        internal static void AddIncludeNames(string text, XsNativeTokens tokens, string includer, CSharpParseOptions options, List<XsUdcRuleSets.Probe> probes)
        {
            bool singleQuotedStrings = options.Dialect.AllowStringsWithSingleQuotes();
            bool foxPro = options.Dialect == XSharpDialect.FoxPro;
            for (int i = 0; i < tokens.Count; i++)
            {
                if (tokens.Type[i] != XSharpLexer.PP_INCLUDE)
                {
                    continue;
                }
                for (int j = i + 1; j < tokens.Count; j++)
                {
                    int channel = tokens.Channel[j];
                    if (channel != TokenConstants.DefaultChannel && channel != XSharpLexer.PREPROCESSORCHANNEL)
                    {
                        continue;
                    }
                    if (tokens.Type[j] == XSharpLexer.STRING_CONST && tokens.Stop[j] >= tokens.Start[j])
                    {
                        var name = XsAntlrTokens.StringText(text, tokens.Start[j], tokens.Stop[j], singleQuotedStrings, foxPro);
                        if (name.Length >= 2)
                        {
                            AddProbe(name, includer, probes);
                        }
                    }
                    break;
                }
            }
        }

        /// <summary>Adds the include name of the string token text <paramref name="quoted"/> (its quotes dropped) once.</summary>
        private static void AddProbe(string quoted, string includer, List<XsUdcRuleSets.Probe> probes)
        {
            var probe = new XsUdcRuleSets.Probe(quoted.Substring(1, quoted.Length - 2), includer);
            if (!probes.Contains(probe))
            {
                probes.Add(probe);
            }
        }
    }
}
