//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Runtime.ExceptionServices;
using System.Text;
using System.Threading.Tasks;
using XSharp.Syntax.Ide;
using XSharp.Syntax.Shared;

namespace XSharp.Syntax.Diff
{
    public sealed class DiffRunOptions
    {
        /// <summary>The corpus; only "core-vo" (CorpusFiles.Files, dialect from CorpusFiles.DialectFor) exists.</summary>
        public string Corpus { get; set; } = "core-vo";

        /// <summary>Optional glob over the repo-relative paths ('/' separators): only matching files are compared.</summary>
        public string FilesGlob { get; set; }

        /// <summary>
        /// An external corpus instead of <see cref="Corpus"/>: the .prg files the *.xsproj projects under
        /// this folder compile, each parsed on both sides with its project's options (ExternalCorpus).
        /// </summary>
        public string CorpusRoot { get; set; }

        /// <summary>Null: <see cref="DefaultAllowlistPath"/>. A missing file means an empty allowlist.</summary>
        public string AllowlistPath { get; set; }

        /// <summary>
        /// The key-set baseline (baseline.tsv). Null: <see cref="DefaultBaselinePath"/>. A missing file is a setup error, except with
        /// <see cref="UpdateBaseline"/> (the update starts from an empty baseline) or <see cref="SelfCheck"/> (no baseline is used).
        /// </summary>
        public string BaselinePath { get; set; }

        /// <summary>
        /// Rewrite <see cref="BaselinePath"/>: stale files are taken over, fixed entries removed, unsupported counts
        /// lowered; new, changed and unsupported+ entries only for the files of <see cref="AcceptGlob"/>. Ignored in self-check.
        /// </summary>
        public bool UpdateBaseline { get; set; }

        /// <summary>With <see cref="UpdateBaseline"/>: glob over the repo-relative paths whose new, changed and unsupported+ entries are taken over.</summary>
        public string AcceptGlob { get; set; }

        /// <summary>Compare the old dump with itself (must give zero differences); the new parser is not run.</summary>
        public bool SelfCheck { get; set; }

        /// <summary>Output folder: old\ (dump), new\ (adapter JSON); the reports are written there by the caller.</summary>
        public string OutDir { get; set; }

        /// <summary>
        /// The files to compare instead of the corpus (absolute, or relative to the repository root); the dialect still
        /// comes from CorpusFiles.DialectFor. For tests over the IDE fixtures.
        /// </summary>
        public IReadOnlyList<string> SourceFiles { get; set; }

        /// <summary>Degree of parallelism of the per-file work (new-side parse, comparison); at least 1. The output does not depend on it.</summary>
        public int Threads { get; set; } = Environment.ProcessorCount;

        /// <summary>
        /// The new side lexes with the native lexer (<c>--native-lexer on|off</c>, default on): <c>IdeOptions.NativeLexer</c> /
        /// <c>IdeParseOptions.NativeLexer</c> of the new side. Off: today's lexer.
        /// </summary>
        public bool NativeLexer { get; set; } = true;

        /// <summary>
        /// Skip oracle C1 for a quick local run: no verdicts, and the V lines of the baseline are neither classified nor
        /// changed by <see cref="UpdateBaseline"/>. Gate runs always run the oracle: <see cref="Gate"/> with NoOracle is a usage error.
        /// The oracle never runs in <see cref="SelfCheck"/>.
        /// </summary>
        public bool NoOracle { get; set; }

        /// <summary>Null: <see cref="DefaultOracleAllowlistPath"/>. A missing file means an empty oracle allowlist.</summary>
        public string OracleAllowlistPath { get; set; }

        /// <summary>
        /// Null: <see cref="DefaultScopePath"/>, where a missing file means an empty scope (every file in scope unless its
        /// project dialect is foreign). An explicitly given file that does not exist is a setup error, as for the baseline.
        /// </summary>
        public string ScopePath { get; set; }

        /// <summary>
        /// The gate run: the exit code is 1 unless the gate view passes (in-scope U 0, every in-scope Mismatch cause xsparser:*,
        /// in-scope V 0, the oracle ran, the whole corpus: a <see cref="FilesGlob"/> run is partial), in addition to the failures of a
        /// plain run. It needs the oracle: together with <see cref="NoOracle"/> or <see cref="SelfCheck"/> it is a usage error.
        /// </summary>
        public bool Gate { get; set; }

        /// <summary>
        /// Only write the file list and the scope of the selected files (<see cref="DiffRun.WriteLists"/>) to <see cref="OutDir"/>;
        /// nothing is compared (the input of "XsParserBaseline colorseam").
        /// </summary>
        public bool WriteLists { get; set; }

        public static string DefaultAllowlistPath => Path.Combine(DiffFolder, "allowlist.json");

        public static string DefaultScopePath => Path.Combine(DiffFolder, "scope.json");

        public static string DefaultOracleAllowlistPath => Path.Combine(DiffFolder, "oracle-allowlist.json");

        public static string DefaultBaselinePath => Path.Combine(DiffFolder, "baseline.tsv");

        private static string DiffFolder => Path.Combine(CorpusFiles.RepoRoot, "src", "Compiler", "src", "Compiler", "XSharpSyntax.Diff");
    }

    public sealed class DiffRunResult
    {
        public IReadOnlyList<IdeDiff> Diffs { get; set; }
        /// <summary>Number of files compared.</summary>
        public int Files { get; set; }
        /// <summary>Files for which either side crashed (one Crash diff each).</summary>
        public int Crashes { get; set; }
        public int OldCrashes { get; set; }
        public int NewCrashes { get; set; }
        /// <summary>Files whose comparison threw (one Crash diff each, its message in Old).</summary>
        public int ComparerCrashes { get; set; }
        /// <summary>Files whose oracle check threw (one Crash diff each, its message in Old).</summary>
        public int OracleCrashes { get; set; }
        /// <summary>
        /// Whether oracle C1 ran (not <see cref="DiffRunOptions.NoOracle"/>, not <see cref="DiffRunOptions.SelfCheck"/>).
        /// </summary>
        public bool OracleRan { get; set; }
        /// <summary>
        /// The oracle verdicts of every file whose check succeeded, in corpus order, with the index of the oracle allowlist entry
        /// that matched a disagreement (null: agreement, or a disagreement that is not allowlisted). Empty when the oracle did not run.
        /// </summary>
        public IReadOnlyList<(string Path, OracleResult Result, int? AllowlistIndex)> Oracle { get; set; } = Array.Empty<(string Path, OracleResult Result, int? AllowlistIndex)>();
        /// <summary>
        /// The V lines against the run's disagreements that are not allowlisted (after an update, against the baseline read back
        /// from disk). Null when the oracle did not run.
        /// </summary>
        public OracleClassification OracleClassification { get; set; }
        public string OracleAllowlistPath { get; set; }
        /// <summary>False: the oracle allowlist file does not exist and the run used an empty one.</summary>
        public bool OracleAllowlistFound { get; set; }
        public IReadOnlyList<int> UnusedOracleAllowlistEntries { get; set; } = Array.Empty<int>();
        public string ScopePath { get; set; }
        /// <summary>False: the scope file does not exist and the run used an empty scope.</summary>
        public bool ScopeFound { get; set; }
        /// <summary>The scope the run classified with.</summary>
        public CorpusScope Scope { get; set; } = CorpusScope.Empty;
        /// <summary>The scope class and its reason (null for a file of a plain Core/VO project) of every file of the run, by repo-relative path.</summary>
        public IReadOnlyDictionary<string, (ScopeClass Class, string Reason)> FileScopes { get; set; } = new Dictionary<string, (ScopeClass Class, string Reason)>();
        /// <summary>The gate view of the run: the in-scope numbers the gate is judged on, the other classes, the scope bookkeeping.</summary>
        public GateView Gate { get; set; } = GateView.Compute(Array.Empty<IdeDiff>(), new Dictionary<string, (ScopeClass Class, string Reason)>(),
            Array.Empty<(string Path, OracleResult Result, int? AllowlistIndex)>(), false, Array.Empty<int>());
        /// <summary>Whether the run was a gate run (<see cref="DiffRunOptions.Gate"/>).</summary>
        public bool GateRun { get; set; }
        /// <summary>
        /// The scope entries that match no file of this run (a partial run leaves entries unused that match corpus files it did not
        /// see; only <see cref="GateView.UnusedScopeEntries"/>, against the whole corpus, fails). Reported only.
        /// </summary>
        public IReadOnlyList<int> ScopeEntriesUnusedInRun { get; set; } = Array.Empty<int>();
        /// <summary>
        /// Files whose cause attribution threw (path, exception type: message), in corpus order. Their diffs are kept,
        /// their Mismatches carry the cause <see cref="CauseAttributor.AttributionError"/>; the exit code does not change.
        /// </summary>
        public List<(string Path, string Message)> AttributionErrors { get; } = new List<(string Path, string Message)>();
        public int Mismatches { get; set; }
        public IReadOnlyList<int> UnusedAllowlistEntries { get; set; }
        public int ExitCode { get; set; }
        public DumpInfo DumpInfo { get; set; }

        public string Corpus { get; set; }
        public string FilesGlob { get; set; }
        public bool SelfCheck { get; set; }
        public string AllowlistPath { get; set; }
        /// <summary>False: the allowlist file does not exist and the run used an empty allowlist.</summary>
        public bool AllowlistFound { get; set; }
        public string BaselinePath { get; set; }
        /// <summary>False: the baseline file does not exist (only possible with --update-baseline, which starts from an empty one, or --self-check).</summary>
        public bool BaselineFound { get; set; }
        /// <summary>
        /// The classification the exit code was computed with: after an update, against the baseline read back from disk.
        /// Null in self-check.
        /// </summary>
        public BaselineResult BaselineResult { get; set; }
        /// <summary>Files with a Crash diff ('/' separators): not compared with the baseline, their entries kept unchanged.</summary>
        public IReadOnlyList<string> NotComparedFiles { get; set; } = Array.Empty<string>();
        public bool BaselineUpdated { get; set; }
        /// <summary>The degree of parallelism the run used (<see cref="DiffRunOptions.Threads"/>).</summary>
        public int Threads { get; set; }
        public TimeSpan OldSideTime { get; set; }
        public TimeSpan NewSideTime { get; set; }
        public TimeSpan Elapsed { get; set; }

        /// <summary>1-based line of the new-side element of a diff (0 when there is none).</summary>
        internal Dictionary<IdeDiff, int> NewLines { get; } = new Dictionary<IdeDiff, int>();

        /// <summary>
        /// The opaque UDC lines of the new side (the report's "command lines" table): per file in corpus order, the
        /// lines XsIdeAdapter found. Empty in self-check.
        /// </summary>
        public List<(string Path, IReadOnlyList<IdeCommandLine> Lines)> CommandLines { get; } = new List<(string Path, IReadOnlyList<IdeCommandLine> Lines)>();
    }

    /// <summary>
    /// The differential run: the file list, XsParserBaseline dump for the old side (once, in batch), the new parser
    /// with the IDE adapter for the new side (in process, in parallel, <see cref="DiffRunOptions.Threads"/>; the result is merged in corpus order), comparison and classification, key-set baseline.
    /// </summary>
    public static class DiffRun
    {
        public const string CoreVoCorpus = "core-vo";

        /// <summary>The usage error of a gate run without the oracle (--gate with --no-oracle or --self-check).</summary>
        public const string GateNeedsOracle = "--gate runs oracle C1 (Gate C1 needs its verdicts): it cannot be combined with --no-oracle or --self-check.";

        /// <summary>The start of the Old text of a Crash diff from a throwing oracle check.</summary>
        public const string OracleCrashPrefix = "oracle (XsOracle.Check): ";

        /// <summary>The verdict as the baseline's V lines and the oracle allowlist write it ("ok", "error").</summary>
        public static string VerdictText(OracleVerdict verdict) => verdict == OracleVerdict.Error ? Baseline.VerdictError : Baseline.VerdictOk;

        /// <summary>
        /// True for the exceptions that mean a usage or setup error (exit code 2): bad arguments or state, a malformed
        /// allowlist, baseline or dump-info file, an unreadable file, or an old-side process that could not be started.
        /// </summary>
        public static bool IsSetupError(Exception ex)
        {
            // Win32Exception: XsParserBaseline.exe could not be started (Process.Start)
            return ex is ArgumentException || ex is InvalidOperationException || ex is AllowlistException || ex is IOException
                || ex is System.ComponentModel.Win32Exception || ex is UnauthorizedAccessException
                || ex is InvalidDataException || ex is System.Text.Json.JsonException || ex is FormatException;
        }

        /// <summary>The file name of the list <see cref="WriteLists"/> writes ("&lt;dialect&gt;TAB&lt;path&gt;[TAB option values]", as old-list.txt).</summary>
        public const string ListFileName = "corpus-list.txt";

        /// <summary>The file name of the scope <see cref="WriteLists"/> writes ("&lt;path&gt;TAB&lt;scope class&gt;TAB&lt;reason&gt;").</summary>
        public const string ScopeFileName = "scope.tsv";

        /// <summary>
        /// Color seam: writes the files a run with <paramref name="o"/> would compare as a list file in the
        /// format of the old side's list (<see cref="ListFileName"/>, repo-relative paths; an external corpus with the option
        /// values of each file's project) and the scope class of each (<see cref="ScopeFileName"/>, the same CorpusScope
        /// classification as the gate view: scope file plus the Dialect of the file's project). Nothing is compared.
        /// </summary>
        /// <returns>The number of files per scope class.</returns>
        public static IReadOnlyDictionary<ScopeClass, int> WriteLists(DiffRunOptions o)
        {
            if (o == null)
            {
                throw new ArgumentNullException(nameof(o));
            }
            if (string.IsNullOrEmpty(o.OutDir))
            {
                throw new ArgumentException("The output folder is missing (--out).", nameof(o));
            }
            var scopePath = Path.GetFullPath(o.ScopePath ?? DiffRunOptions.DefaultScopePath);
            if (!File.Exists(scopePath) && o.ScopePath != null)
            {
                throw new InvalidOperationException("The scope file " + scopePath + " does not exist.");
            }
            var scope = File.Exists(scopePath) ? CorpusScope.Load(scopePath) : CorpusScope.Empty;
            var files = SelectFiles(o, out _);
            Dictionary<string, (string Dialect, IReadOnlyList<string> Options)> external = null;
            if (o.CorpusRoot != null)
            {
                external = ExternalCorpus.Files(o.CorpusRoot)
                    .ToDictionary(f => CorpusFiles.ToRelative(f.Path), f => (f.Dialect, f.Options), StringComparer.OrdinalIgnoreCase);
            }
            var outDir = Path.GetFullPath(o.OutDir);
            Directory.CreateDirectory(outDir);
            var list = new StringBuilder();
            var scopes = new StringBuilder();
            var counts = new Dictionary<ScopeClass, int>();
            foreach (var f in files)
            {
                list.Append(external != null ? external[f].Dialect : CorpusFiles.DialectFor(f)).Append('\t').Append(f);
                // the option columns as the run gives them to the old side (RepoOptions: the FoxPro files of the repo corpus)
                var values = external != null ? external[f].Options : CorpusFiles.OptionValuesFor(f);
                if (values.Count > 0)
                {
                    list.Append('\t').Append(string.Join("\t", values));
                }
                list.Append("\r\n");
                var (cls, reason) = scope.Classify(f, CorpusFiles.ProjectDialectFor(f));
                scopes.Append(f).Append('\t').Append(ScopeNames.Text(cls)).Append('\t').Append(reason ?? "").Append("\r\n");
                counts[cls] = counts.TryGetValue(cls, out int n) ? n + 1 : 1;
            }
            File.WriteAllText(Path.Combine(outDir, ListFileName), list.ToString(), new UTF8Encoding(false));
            File.WriteAllText(Path.Combine(outDir, ScopeFileName), scopes.ToString(), new UTF8Encoding(false));
            return counts;
        }

        /// <summary>
        /// The parse option values of the repo corpus files that have any (<see cref="CorpusFiles.OptionValuesFor"/>: the FoxPro
        /// files), keyed by the list's paths; the other files are not in the dictionary and are parsed with their dialect alone.
        /// </summary>
        internal static Dictionary<string, IReadOnlyList<string>> RepoOptions(IEnumerable<string> files)
        {
            var result = new Dictionary<string, IReadOnlyList<string>>(StringComparer.OrdinalIgnoreCase);
            foreach (var f in files)
            {
                var values = CorpusFiles.OptionValuesFor(f);
                if (values.Count > 0)
                {
                    result[f] = values;
                }
            }
            return result;
        }

        /// <param name="runOldDump">(list of (dialect, repo-relative path), dump folder) → the folder with {index:D5}.json and
        /// dump-info.json. Null: XsParserBaseline.exe dump (<see cref="RunXsParserBaseline"/>).</param>
        /// <param name="runOracle">(text, absolute path, dialect) → the oracle verdicts of one file, called from the worker threads.
        /// Null: <see cref="XsOracle.Check"/>. A hook for the tests (an exception becomes a Crash diff of that file).</param>
        public static DiffRunResult Run(DiffRunOptions o, Func<IReadOnlyList<(string Dialect, string Path)>, string, string> runOldDump = null,
            Func<string, string, string, OracleResult> runOracle = null)
        {
            if (o == null)
            {
                throw new ArgumentNullException(nameof(o));
            }
            if (string.IsNullOrEmpty(o.OutDir))
            {
                throw new ArgumentException("The output folder is missing (--out).", nameof(o));
            }
            if (o.Threads < 1)
            {
                throw new ArgumentException("Threads must be at least 1 (was " + o.Threads.ToString(CultureInfo.InvariantCulture) + ").", nameof(o));
            }
            if (o.Gate && (o.NoOracle || o.SelfCheck))
            {
                // Gate C1 is judged on the oracle's verdicts: without them the in-scope V would count as 0
                throw new ArgumentException(GateNeedsOracle, nameof(o));
            }
            var total = Stopwatch.StartNew();
            var result = new DiffRunResult
            {
                Threads = o.Threads,
                Corpus = o.SourceFiles != null ? "(explicit file list)" : o.Corpus,
                FilesGlob = o.FilesGlob,
                SelfCheck = o.SelfCheck,
                AllowlistPath = Path.GetFullPath(o.AllowlistPath ?? DiffRunOptions.DefaultAllowlistPath),
                BaselinePath = Path.GetFullPath(o.BaselinePath ?? DiffRunOptions.DefaultBaselinePath),
                OracleAllowlistPath = Path.GetFullPath(o.OracleAllowlistPath ?? DiffRunOptions.DefaultOracleAllowlistPath),
                ScopePath = Path.GetFullPath(o.ScopePath ?? DiffRunOptions.DefaultScopePath),
                OracleRan = !o.NoOracle && !o.SelfCheck,
                GateRun = o.Gate,
            };
            result.ScopeFound = File.Exists(result.ScopePath);
            if (!result.ScopeFound && o.ScopePath != null)
            {
                // a typo in --scope must not silently put every foreign-dialect and invalid-code file in scope
                throw new InvalidOperationException("The scope file " + result.ScopePath + " does not exist.");
            }
            var scope = result.ScopeFound ? CorpusScope.Load(result.ScopePath) : CorpusScope.Empty;
            result.Scope = scope;
            result.AllowlistFound = File.Exists(result.AllowlistPath);
            var allowlist = result.AllowlistFound ? Allowlist.Load(result.AllowlistPath) : Allowlist.Empty;
            result.OracleAllowlistFound = File.Exists(result.OracleAllowlistPath);
            var oracleAllowlist = result.OracleAllowlistFound ? OracleAllowlist.Load(result.OracleAllowlistPath) : OracleAllowlist.Empty;
            // the repo corpus: the FoxPro files with their project's parse options, as the old and the new side get them;
            // an external corpus keeps the dialect alone here, as before
            // (an external corpus: the FoxPro projects' options too, so the oracle sees the memvar option the fixture corpus sets)
            Dictionary<string, (string Dialect, IReadOnlyList<string> Options)> external = null;
            var oracle = result.OracleRan
                ? runOracle ?? ((t, p, d) => XsOracle.Check(t, p, d, o.CorpusRoot == null ? CorpusFiles.OptionValuesFor(p)
                    : string.Equals(d, CorpusFiles.FoxPro, StringComparison.Ordinal) && external != null
                      && external.TryGetValue(CorpusFiles.ToRelative(p), out var ext) ? ext.Options : null))
                : null;
            result.BaselineFound = File.Exists(result.BaselinePath);
            if (!result.BaselineFound && !o.UpdateBaseline && !o.SelfCheck)
            {
                // a typo in --baseline must not silently disable the guard (every file would be stale, exit 0)
                throw new InvalidOperationException("The baseline file " + result.BaselinePath + " does not exist. Create it with --update-baseline.");
            }
            var baseline = result.BaselineFound ? Baseline.Load(result.BaselinePath) : new Baseline();

            var files = SelectFiles(o, out var allFiles);
            // an external corpus: the dialect and parse options of each file's project, keyed like the file list
            if (o.CorpusRoot != null)
            {
                external = ExternalCorpus.Files(o.CorpusRoot)
                    .ToDictionary(f => CorpusFiles.ToRelative(f.Path), f => (f.Dialect, f.Options), StringComparer.OrdinalIgnoreCase);
            }
            var list = files.Select(f => (Dialect: external != null ? external[f].Dialect : CorpusFiles.DialectFor(f), Path: f)).ToList();
            // the option values of each file: the project's (external corpus), or for the repo corpus those of the FoxPro files
            // (CorpusFiles.OptionValuesFor, empty for every other dialect); the old side gets them as list columns
            var fileOptions = external?.ToDictionary(p => p.Key, p => p.Value.Options, StringComparer.OrdinalIgnoreCase)
                ?? RepoOptions(files);
            // the scope class of every file, from the scope file and the Dialect of the file's project
            var fileScopes = new Dictionary<string, (ScopeClass Class, string Reason)>(StringComparer.Ordinal);
            foreach (var f in files)
            {
                fileScopes[f] = scope.Classify(f, CorpusFiles.ProjectDialectFor(f));
            }
            result.FileScopes = fileScopes;
            var outDir = Path.GetFullPath(o.OutDir);
            var oldDir = Path.Combine(outDir, "old");
            var newDir = Path.Combine(outDir, "new");
            Recreate(oldDir);
            Recreate(newDir);

            var watch = Stopwatch.StartNew();
            var dumpDir = (runOldDump ?? ((l, d) => RunXsParserBaseline(l, d, fileOptions)))(list, oldDir);
            result.OldSideTime = watch.Elapsed;
            var infoPath = Path.Combine(dumpDir, DumpInfo.FileName);
            if (!File.Exists(infoPath))
            {
                throw new InvalidOperationException("The old-side dump wrote no " + DumpInfo.FileName + " in " + dumpDir + ".");
            }
            result.DumpInfo = DumpInfo.Read(infoPath);
            // the provenance of both old-side DLLs is required in every report
            if (string.IsNullOrEmpty(result.DumpInfo.VsParserDll) || string.IsNullOrEmpty(result.DumpInfo.CodeModelDll))
            {
                throw new InvalidOperationException(DumpInfo.FileName + " in " + dumpDir + " lacks vsParserDll or codeModelDll: the old-side provenance is required.");
            }
            if (result.DumpInfo.LoadedFromGac)
            {
                throw new InvalidOperationException("The old side loaded a GAC copy of XSharp.VSParser or XSharp.CodeModel (the dev build must be loaded): "
                    + result.DumpInfo.VsParserDll + ", " + result.DumpInfo.CodeModelDll);
            }

            var diffs = new List<IdeDiff>();
            watch.Restart();
            // the per-file work is independent: each file writes only its own slot of the array and its own new\NNNNN.json
            var perFile = new FileResult[list.Count];
            try
            {
                Parallel.For(0, list.Count, new ParallelOptions { MaxDegreeOfParallelism = o.Threads },
                    i => perFile[i] = CompareFile(o, allowlist, oracle, dumpDir, newDir, i, list[i].Dialect, list[i].Path,
                        fileOptions != null && fileOptions.TryGetValue(list[i].Path, out var vsValues) ? vsValues : null));
            }
            catch (AggregateException ex) when (ex.InnerExceptions.Count > 0)
            {
                // keep the exception type: IsSetupError looks at it
                ExceptionDispatchInfo.Capture(ex.InnerExceptions[0]).Throw();
            }
            // the merge is sequential and in corpus order, so the output does not depend on Threads
            var oracleResults = new List<(string Path, OracleResult Result, int? AllowlistIndex)>();
            // the disagreements that are not allowlisted: they are classified against the V lines
            var disagreements = new Dictionary<string, (string Antlr, string New)>(StringComparer.Ordinal);
            foreach (var file in perFile)
            {
                if (file.OracleCrash)
                {
                    result.OracleCrashes++;
                }
                // a crashed file is not compared: its verdicts are not counted and do not mark an allowlist entry as used
                if (file.Oracle != null && !file.Diffs.Any(d => d.Category == DiffCategory.Crash))
                {
                    int? index = null;
                    if (!file.Oracle.Agree)
                    {
                        var antlr = VerdictText(file.Oracle.Antlr);
                        var neu = VerdictText(file.Oracle.New);
                        index = oracleAllowlist.Match(file.Path, antlr, neu, file.Oracle.NewFirstDiagnostic);
                        if (!index.HasValue)
                        {
                            disagreements[file.Path] = (antlr, neu);
                        }
                    }
                    oracleResults.Add((file.Path, file.Oracle, index));
                }
                if (file.OldCrash)
                {
                    result.OldCrashes++;
                }
                if (file.NewCrash)
                {
                    result.NewCrashes++;
                }
                if (file.ComparerCrash)
                {
                    result.ComparerCrashes++;
                }
                if (file.AttributionError != null)
                {
                    result.AttributionErrors.Add((file.Path, file.AttributionError));
                }
                if (file.CommandLines.Count > 0)
                {
                    result.CommandLines.Add((file.Path, file.CommandLines));
                }
                for (int k = 0; k < file.Diffs.Count; k++)
                {
                    var d = file.Diffs[k];
                    d.Scope = fileScopes[file.Path].Class;
                    diffs.Add(d);
                    if (d.Category == DiffCategory.Mismatch || d.Frozen)
                    {
                        result.NewLines[d] = file.NewLines[k];
                    }
                }
            }
            result.NewSideTime = watch.Elapsed;

            result.Diffs = diffs;
            result.Files = list.Count;
            result.Crashes = diffs.Count(d => d.Category == DiffCategory.Crash);
            result.Mismatches = diffs.Count(d => d.Category == DiffCategory.Mismatch);
            result.UnusedAllowlistEntries = allowlist.UnusedEntries();
            result.Oracle = oracleResults;
            // without the oracle no entry can be used: reporting them all as unused would be noise
            result.UnusedOracleAllowlistEntries = result.OracleRan ? oracleAllowlist.UnusedEntries() : Array.Empty<int>();
            // a scope entry that matches no file of the whole corpus (not only of this run) is stale: a partial run (--files, an
            // explicit file list) never fails on files it did not see and only reports the entries it did not use
            result.ScopeEntriesUnusedInRun = scope.EntriesMatchingNothing(files);
            // a --files run sees a part of the corpus: its gate view is partial, never a PASS
            result.Gate = GateView.Compute(diffs, fileScopes, oracleResults, result.OracleRan, scope.EntriesMatchingNothing(allFiles),
                partial: !string.IsNullOrEmpty(o.FilesGlob));
            if (o.SelfCheck)
            {
                result.ExitCode = diffs.Count == 0 ? 0 : 1;
            }
            else
            {
                result.BaselineResult = ClassifyAndUpdate(o, result, baseline, diffs, list.Select(f => f.Path), result.OracleRan ? disagreements : null);
                result.ExitCode = result.Crashes > 0 || result.BaselineResult.Fails || (result.OracleClassification?.Fails ?? false)
                    || result.Gate.BookkeepingFails || (o.Gate && !result.Gate.Pass) ? 1 : 0;
            }
            result.Elapsed = total.Elapsed;
            return result;
        }

        /// <summary>What one file contributes to the run; produced by a worker, merged in corpus order.</summary>
        private sealed class FileResult
        {
            public bool OldCrash;
            public bool NewCrash;
            public bool ComparerCrash;
            public bool OracleCrash;
            /// <summary>The oracle verdicts; null when the oracle did not run or threw.</summary>
            public OracleResult Oracle;
            /// <summary>The exception of a failed cause attribution (type: message); null when it succeeded or did not run.</summary>
            public string AttributionError;
            /// <summary>The repo-relative path of the file.</summary>
            public string Path;
            public IReadOnlyList<IdeDiff> Diffs;
            /// <summary>New-side line per diff (parallel to <see cref="Diffs"/>; only used for Mismatch and frozen Allowlisted diffs).</summary>
            public int[] NewLines;
            /// <summary>The opaque UDC lines of the new side (empty in self-check or after a new-side crash).</summary>
            public IReadOnlyList<IdeCommandLine> CommandLines = Array.Empty<IdeCommandLine>();
        }

        /// <param name="oracle">The oracle check (text, absolute path, dialect); null when the oracle does not run.</param>
        private static FileResult CompareFile(DiffRunOptions o, Allowlist allowlist, Func<string, string, string, OracleResult> oracle,
            string dumpDir, string newDir, int i, string dialect, string path, IReadOnlyList<string> vsValues = null)
        {
            var oldFile = ReadOld(dumpDir, i, dialect, path);
            // the source is read once per file, for the adapter and for the lazily built facts
            var sourceText = new Lazy<string>(() => File.ReadAllText(CorpusFiles.ToAbsolute(path)));
            IdeFile newFile;
            IReadOnlyList<IdeCommandLine> commandLines = Array.Empty<IdeCommandLine>();
            if (o.SelfCheck)
            {
                newFile = ReadOld(dumpDir, i, dialect, path);
            }
            else
            {
                newFile = BuildNew(dialect, path, sourceText, vsValues, o.CorpusRoot != null, o.NativeLexer, out commandLines);
                Write(newFile, Path.Combine(newDir, JsonName(i)));
            }
            var r = new FileResult { Path = path, OldCrash = oldFile.Crash != null, NewCrash = newFile.Crash != null, CommandLines = commandLines };
            // built on first use: by an allowlist entry with "when", or by the cause attribution of a file with mismatches
            var facts = new Lazy<OldFacts>(() => OldFacts.Build(oldFile, sourceText.Value, CorpusFiles.ToAbsolute(path)));
            try
            {
                r.Diffs = IdeComparer.Compare(oldFile, newFile, allowlist, IdeArea.All, facts);
            }
            catch (Exception ex)
            {
                // one bad model must not end the run: the file counts as a crash
                r.ComparerCrash = true;
                r.Diffs = new[]
                {
                    new IdeDiff { File = path, Area = IdeArea.All, Category = DiffCategory.Crash, Rule = DiffRule.Value, Field = "crash",
                        Old = "comparer (IdeComparer.Compare): " + ex.GetType().FullName + ": " + ex.Message },
                };
            }
            if (!r.ComparerCrash && r.Diffs.Any(d => d.Category == DiffCategory.Mismatch))
            {
                try
                {
                    CauseAttributor.Attribute(r.Diffs, oldFile, newFile, facts.Value, commandLines);
                }
                catch (Exception ex)
                {
                    // the cause never changes the classification or the exit code; the diffs are kept and the
                    // failure is listed in the report's cause section
                    foreach (var d in r.Diffs.Where(d => d.Category == DiffCategory.Mismatch))
                    {
                        d.Cause = CauseAttributor.AttributionError;
                    }
                    r.AttributionError = ex.GetType().FullName + ": " + ex.Message;
                }
            }
            if (oracle != null)
            {
                try
                {
                    r.Oracle = oracle(sourceText.Value, CorpusFiles.ToAbsolute(path), dialect);
                }
                catch (Exception ex)
                {
                    // a parser crash in the oracle (XsOracle no longer swallows it) must not end the run: the file
                    // counts as a crash and is excluded from the baseline classification like every crashed file
                    r.OracleCrash = true;
                    r.Diffs = r.Diffs.Concat(new[]
                    {
                        new IdeDiff { File = path, Area = IdeArea.All, Category = DiffCategory.Crash, Rule = DiffRule.Value, Field = "crash",
                            Old = OracleCrashPrefix + ex.GetType().FullName + ": " + ex.Message },
                    }).ToList();
                }
            }
            r.NewLines = new int[r.Diffs.Count];
            for (int k = 0; k < r.Diffs.Count; k++)
            {
                if (r.Diffs[k].Category == DiffCategory.Mismatch || r.Diffs[k].Frozen)
                {
                    r.NewLines[k] = NewLine(newFile, r.Diffs[k]);
                }
            }
            return r;
        }

        /// <summary>
        /// Classifies the run against the baseline and, with <see cref="DiffRunOptions.UpdateBaseline"/>, writes the
        /// updated baseline and classifies again against the file read back from disk. <paramref name="oracleDisagreements"/>
        /// (null: the oracle did not run) are classified against the V lines the same way (<see cref="DiffRunResult.OracleClassification"/>);
        /// without the oracle the V lines are copied verbatim, also those of removed files.
        /// </summary>
        private static BaselineResult ClassifyAndUpdate(DiffRunOptions o, DiffRunResult result, Baseline baseline, List<IdeDiff> allDiffs, IEnumerable<string> runFiles,
            IReadOnlyDictionary<string, (string Antlr, string New)> oracleDisagreements)
        {
            // a file with a crash is not compared with the baseline: its entries stay as they are (none fixed, stale, new or
            // changed) and an update keeps them verbatim; the crash itself fails the run
            var crashed = new HashSet<string>(allDiffs.Where(d => d.Category == DiffCategory.Crash).Select(d => d.File.Replace('\\', '/')), StringComparer.Ordinal);
            result.NotComparedFiles = crashed.OrderBy(p => p, StringComparer.Ordinal).ToList();
            var diffs = allDiffs.Where(d => !crashed.Contains(d.File.Replace('\\', '/'))).ToList();
            // the keys are the repo-relative '/' paths of the file list, the same strings the diffs carry in File
            var runHashes = new Dictionary<string, string>(StringComparer.Ordinal);
            foreach (var path in runFiles)
            {
                if (!crashed.Contains(path))
                {
                    runHashes[path] = Baseline.HashFile(CorpusFiles.ToAbsolute(path));
                }
            }
            Func<string, bool> removedCandidate = path => !crashed.Contains(path) && IsRemovedCandidate(o, path);

            var classified = BaselineComparer.Classify(baseline, diffs, runHashes, removedCandidate);
            // the oracle's compared files: the run's files without the crashed ones (their V lines stay as they are)
            var compared = new HashSet<string>(runHashes.Keys, StringComparer.Ordinal);
            if (oracleDisagreements != null)
            {
                result.OracleClassification = OracleComparer.Classify(baseline, oracleDisagreements, compared, new HashSet<string>(classified.StaleFiles, StringComparer.Ordinal));
            }
            if (!o.UpdateBaseline)
            {
                return classified;
            }
            Func<string, bool> accept = null;
            if (!string.IsNullOrEmpty(o.AcceptGlob))
            {
                var acceptGlob = Allowlist.GlobToRegex(o.AcceptGlob.Replace('\\', '/'));
                accept = path => acceptGlob.IsMatch(path);
            }
            var updated = BaselineComparer.Update(baseline, diffs, runHashes, classified, accept);
            // BaselineComparer.Update writes F, M, A and U lines; the V lines start from the baseline's
            foreach (var kv in baseline.Verdicts)
            {
                updated.Verdicts[kv.Key] = kv.Value;
            }
            if (oracleDisagreements != null)
            {
                var stale = new HashSet<string>(classified.StaleFiles, StringComparer.Ordinal);
                // removed as BaselineComparer.Update computes it: stale and not in the run (crashed files are never stale)
                var removed = new HashSet<string>(stale.Where(p => !runHashes.ContainsKey(p)), StringComparer.Ordinal);
                // a --no-oracle update drops a removed file's F line but keeps its V line; no later run sees that file
                // as stale, so a V line without an F line counts as removed under the same rule (not in the run, covered by it)
                var hashed = new HashSet<string>(baseline.FileHashes.Keys.Select(p => p.Replace('\\', '/')), StringComparer.Ordinal);
                foreach (var path in baseline.Verdicts.Keys)
                {
                    if (!hashed.Contains(path) && !runHashes.ContainsKey(path) && removedCandidate(path))
                    {
                        removed.Add(path);
                    }
                }
                OracleComparer.Update(updated, oracleDisagreements, compared, stale, removed, result.OracleClassification, accept);
            }
            updated.Save(result.BaselinePath);
            result.BaselineUpdated = true;
            // the exit code and the report use the baseline as written: this also proves that the file round-trips
            foreach (var d in diffs)
            {
                d.Baseline = null;
            }
            var reloaded = Baseline.Load(result.BaselinePath);
            var reclassified = BaselineComparer.Classify(reloaded, diffs, runHashes, removedCandidate);
            if (oracleDisagreements != null)
            {
                result.OracleClassification = OracleComparer.Classify(reloaded, oracleDisagreements, compared, new HashSet<string>(reclassified.StaleFiles, StringComparer.Ordinal));
            }
            return reclassified;
        }

        /// <summary>
        /// Whether a baseline file that is not in the run counts as removed (stale): only when the run covers it, i.e. a corpus
        /// run (no <see cref="DiffRunOptions.SourceFiles"/>) whose --files glob, if any, matches <paramref name="path"/> ('/' separators).
        /// </summary>
        public static bool IsRemovedCandidate(DiffRunOptions o, string path)
        {
            if (o.SourceFiles != null)
            {
                return false;
            }
            return string.IsNullOrEmpty(o.FilesGlob) || Allowlist.GlobToRegex(o.FilesGlob.Replace('\\', '/')).IsMatch(path);
        }

        /// <summary>
        /// The repo-relative paths ('/' separators) of the files to compare, in corpus order. <paramref name="allFiles"/> is the
        /// file list before the --files glob (the whole corpus; for an explicit file list the corpus plus that list): the scope entries
        /// are checked against it, so a partial run never fails on entries that match corpus files it did not see.
        /// </summary>
        private static List<string> SelectFiles(DiffRunOptions o, out List<string> allFiles)
        {
            IEnumerable<string> files;
            if (o.CorpusRoot != null)
            {
                files = ExternalCorpus.Files(o.CorpusRoot).Select(f => f.Path).ToList();
            }
            else if (o.SourceFiles != null)
            {
                files = o.SourceFiles;
            }
            else if (string.Equals(o.Corpus ?? CoreVoCorpus, CoreVoCorpus, StringComparison.OrdinalIgnoreCase))
            {
                files = CorpusFiles.Files();
            }
            else
            {
                throw new ArgumentException("Unknown corpus '" + o.Corpus + "' (only " + CoreVoCorpus + ").");
            }
            var relative = files.Select(f => CorpusFiles.ToRelative(CorpusFiles.ToAbsolute(f))).ToList();
            allFiles = relative;
            if (o.SourceFiles != null)
            {
                // an explicit file list (the tests' fixtures): the corpus is still the universe of the scope entries, plus the list itself
                allFiles = CorpusFiles.Files().Select(CorpusFiles.ToRelative).Concat(relative).Distinct(StringComparer.OrdinalIgnoreCase).ToList();
            }
            if (!string.IsNullOrEmpty(o.FilesGlob))
            {
                var glob = Allowlist.GlobToRegex(o.FilesGlob.Replace('\\', '/'));
                relative = relative.Where(f => glob.IsMatch(f)).ToList();
            }
            return relative;
        }

        private static void Recreate(string dir)
        {
            if (Directory.Exists(dir))
            {
                Directory.Delete(dir, true);
            }
            Directory.CreateDirectory(dir);
        }

        private static string JsonName(int index) => index.ToString("D5", CultureInfo.InvariantCulture) + ".json";

        /// <summary>The old-side JSON of file <paramref name="index"/>; a missing or unreadable file is an old-side crash.</summary>
        private static IdeFile ReadOld(string dumpDir, int index, string dialect, string path)
        {
            var json = Path.Combine(dumpDir, JsonName(index));
            if (!File.Exists(json))
            {
                return new IdeFile { Path = path, Dialect = dialect, Crash = "old side: XsParserBaseline wrote no " + JsonName(index) };
            }
            try
            {
                IdeFile file;
                using (var reader = new StreamReader(json, Encoding.UTF8))
                {
                    file = IdeJsonReader.Read(reader);
                }
                if (string.IsNullOrEmpty(file.Path))
                {
                    file.Path = path;
                }
                else if (!SamePath(file.Path, path))
                {
                    // the dump's index does not belong to this file: comparing it would give meaningless diffs
                    return new IdeFile { Path = path, Dialect = dialect, Crash = "old side: dump index " + index.ToString(CultureInfo.InvariantCulture) + " is " + file.Path + ", expected " + path };
                }
                return file;
            }
            catch (Exception ex)
            {
                return new IdeFile { Path = path, Dialect = dialect, Crash = "old side: " + JsonName(index) + " is not readable: " + ex.Message };
            }
        }

        private static bool SamePath(string a, string b)
            => string.Equals(a.Replace('\\', '/'), b.Replace('\\', '/'), StringComparison.OrdinalIgnoreCase);

        /// <summary>The adapter model of a file (entities, blocks and locals) and its opaque UDC lines; an exception is a new-side crash.</summary>
        /// <param name="vsValues">The file's parse option values; null: none.</param>
        /// <param name="external">The file belongs to an external corpus: it is parsed through the VS facade with <paramref name="vsValues"/>.</param>
        /// <param name="nativeLexer">The new side's lexer switch (<see cref="DiffRunOptions.NativeLexer"/>).</param>
        private static IdeFile BuildNew(string dialect, string path, Lazy<string> sourceText, IReadOnlyList<string> vsValues, bool external, bool nativeLexer,
            out IReadOnlyList<IdeCommandLine> commandLines)
        {
            commandLines = Array.Empty<IdeCommandLine>();
            try
            {
                var text = sourceText.Value;
                if (external && vsValues != null)
                {
                    // an external corpus file: its project's options, through the facade the VS code model uses
                    var options = new IdeParseOptions { Dialect = dialect, VsValues = vsValues, SourcePath = CorpusFiles.ToAbsolute(path), Blocks = true, Locals = true, NativeLexer = nativeLexer };
                    var result = XsIdeDocument.Parse(text, options).Current.File;
                    result.Path = path;
                    return result;
                }
                // a repo corpus file: the FoxPro files with their project's parse option values, the rest with none
                var file = XsIdeAdapter.Build(text, path,
                    new IdeOptions { Dialect = dialect, VsValues = vsValues, Blocks = true, Locals = true, SourcePath = CorpusFiles.ToAbsolute(path), NativeLexer = nativeLexer },
                    out var lines);
                commandLines = lines;
                return file;
            }
            catch (Exception ex)
            {
                return new IdeFile { Path = path, Dialect = dialect, Crash = ex.GetType().FullName + ": " + ex.Message };
            }
        }

        private static void Write(IdeFile file, string path)
        {
            using (var writer = new StreamWriter(path, false, new UTF8Encoding(false)))
            {
                IdeJson.Write(file, writer);
            }
        }

        // ---- the new-side line of a diff (report excerpts) ----

        private static int NewLine(IdeFile n, IdeDiff d)
        {
            switch (d.Area)
            {
                case IdeArea.Entities:
                    var entity = IdeLookup.Entity(n, d.Key);
                    return entity?.Span == null ? 0 : entity.Span.StartLine + 1;
                case IdeArea.Blocks:
                    var block = IdeLookup.Block(n, d.Key);
                    return block == null ? 0 : block.Token.Line + 1;
                case IdeArea.Locals:
                    var local = IdeLookup.Local(n, d.Key);
                    return local?.Span == null ? 0 : local.Span.StartLine + 1;
                default:
                    return 0;
            }
        }

        // ---- the old side ----

        /// <summary>
        /// Runs "XsParserBaseline.exe dump" once for the whole list, from the repository root (the paths are repo-relative)
        /// with DEVPATH=Artifacts\Shared\&lt;configuration&gt;\. The exe and DEVPATH use the configuration this
        /// runner was built in, else the other one.
        /// </summary>
        public static string RunXsParserBaseline(IReadOnlyList<(string Dialect, string Path)> list, string outDir)
            => RunXsParserBaseline(list, outDir, null);

        /// <summary>
        /// <see cref="RunXsParserBaseline(IReadOnlyList{ValueTuple{string, string}}, string)"/> with the parse option values of
        /// the files of an external corpus (<paramref name="fileOptions"/>, keyed by the list's paths): appended to their list
        /// lines as further tab-separated columns, which the dump passes to the file's project.
        /// </summary>
        public static string RunXsParserBaseline(IReadOnlyList<(string Dialect, string Path)> list, string outDir,
            IReadOnlyDictionary<string, IReadOnlyList<string>> fileOptions)
        {
            var root = CorpusFiles.RepoRoot;
#if DEBUG
            var configurations = new[] { "Debug", "Release" };
#else
            var configurations = new[] { "Release", "Debug" };
#endif
            string exe = null, configuration = null;
            foreach (var c in configurations)
            {
                var candidate = Path.Combine(root, "Artifacts", "bin", "XsParserBaseline", c, "XsParserBaseline.exe");
                if (File.Exists(candidate))
                {
                    exe = candidate;
                    configuration = c;
                    break;
                }
            }
            if (exe == null)
            {
                throw new InvalidOperationException("XsParserBaseline.exe is not built (Artifacts\\bin\\XsParserBaseline\\<configuration>); build the old side, see XSharpSyntax.Diff\\README.md.");
            }
            Directory.CreateDirectory(outDir);
            var listFile = Path.Combine(Path.GetDirectoryName(Path.GetFullPath(outDir)), "old-list.txt");
            File.WriteAllLines(listFile, list.Select(f => f.Dialect + "\t" + f.Path +
                (fileOptions != null && fileOptions.TryGetValue(f.Path, out var values) ? "\t" + string.Join("\t", values) : "")), new UTF8Encoding(false));
            var psi = new ProcessStartInfo(exe, "dump \"" + listFile + "\" \"" + outDir + "\"")
            {
                WorkingDirectory = root,
                UseShellExecute = false,
            };
            psi.Environment["DEVPATH"] = Path.Combine(root, "Artifacts", "Shared", configuration) + Path.DirectorySeparatorChar;
            using (var process = Process.Start(psi))
            {
                process.WaitForExit();
                if (process.ExitCode != 0)
                {
                    throw new InvalidOperationException("XsParserBaseline dump failed with exit code " + process.ExitCode.ToString(CultureInfo.InvariantCulture) + ".");
                }
            }
            return outDir;
        }
    }
}
