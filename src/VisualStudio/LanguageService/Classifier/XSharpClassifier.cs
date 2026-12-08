//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
//------------------------------------------------------------------------------

using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using Microsoft.VisualStudio.Language.StandardClassification;
using Microsoft.VisualStudio.Shell;
using Microsoft.VisualStudio.Text;
using Microsoft.VisualStudio.Text.Classification;
using Microsoft.VisualStudio.Threading;
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Linq;
using System.Threading.Tasks;
using XSharpModel;
using Task = System.Threading.Tasks.Task;
using XSharp.Settings;
using XSharp.Support;
using XSharp.LanguageService.Colorizer;
namespace XSharp.LanguageService
{
    /// <summary>
    /// Classifier that classifies all text as an instance of the "XSharpClassifier" classification type.
    /// There is one classifier per (visible) editor window.
    /// VS delays creating the classifier until the window is shown for the first time
    /// We can store data in the classifier
    /// </summary>
    public class XSharpClassifier : IClassifier
    {
        // The OS thread id in the parse log lines, to match a step with an ETW trace of the same run
        [System.Runtime.InteropServices.DllImport("kernel32.dll")]
        internal static extern uint GetCurrentThreadId();

        #region Static Fields
        static private IClassificationType xsharpKeywordType;
        static private IClassificationType xsharpIdentifierType;
        static private IClassificationType xsharpCommentType;
        static private IClassificationType xsharpOperatorType;
        static private IClassificationType xsharpStringType;
        static private IClassificationType xsharpNumberType;
        static private IClassificationType xsharpPPType;
        static private IClassificationType xsharpRegionStart;
        static private IClassificationType xsharpRegionStop;
        static private IClassificationType xsharpInactiveType;
        static private IClassificationType xsharpLiteralType;
        static private IClassificationType xsharpTextType;
        #endregion

        #region Private Fields
        private readonly object gate = new object();
        private readonly SourceWalker _sourceWalker;
        private readonly ITextBuffer _buffer;
        private XDocument _document = null;
        private XFile _file = null;

        private XClassificationSpans _colorTags = new XClassificationSpans();
        private IList<ClassificationSpan> _lexerRegions = null;
        private IList<ClassificationSpan> _parserRegions = null;
        private readonly bool _first = true;

        // The text the current tokens were lexed from (for the LexerTokenSource), under gate
        private string _lexedText;
        private ITextSnapshot _lexedSnapshot;
        // The reusable result lists of ColorCore.ClassifyAll (taken with Interlocked.Exchange while in use)
        private ColorResult _colorResult;
        private XSharpLineState _lineState;
        private XSharpLineKeywords _lineKeywords;
        private volatile bool IsLexing = false;
        private volatile bool IsStarted = false;
        private bool _needsKeywords = false;
        private bool forceRepaint = false;
        // the new parser's document of this buffer, created by the first new-parser parse and serialized by
        // _ideGate; only ParseWithNewParserAsync touches it, so with the option off XSharp.Syntax.Ide is never loaded
        private IdeDocumentState _ideState;
        private readonly System.Threading.SemaphoreSlim _ideGate = new System.Threading.SemaphoreSlim(1, 1);
        // The project and parse options of the next new parse (under _ideGate); a new key starts a new _ideState
        private readonly ParseOptionsKeys<XParseOptions> _optionsKeys =
            new ParseOptionsKeys<XParseOptions>(options => ParseOptionsKey.Describe(options.Dialect.ToString(), options.VsValues));
        // Bumped under gate for every lex result that replaces the XDocument's tokens (ClassifyBuffer, the new path's
        // lazy version); the token list itself is refilled in place, so its identity says nothing
        private long _lexGeneration;
        // The option-off path's XsParser parse per lex generation (a JoinableTask, so a UI-thread Parse() joins it)
        private readonly OncePerGeneration<JoinableTask<bool>> _oldParses =
            new OncePerGeneration<JoinableTask<bool>>(parse => parse.Task.IsFaulted || parse.Task.IsCanceled);

        // New path: the parse of the last hand-over, keyed by _ideState and its snapshot (under _ideGate)
        private readonly HandedOverParse<JoinableTask<bool>> _newParses =
            new HandedOverParse<JoinableTask<bool>>(parse => parse.Task.IsFaulted || parse.Task.IsCanceled);

        // Done and Fallback: the result of a conversion (ConvertNewParse; Fallback: the lexer-only colors, the model kept);
        // Stale, AlreadyCurrent and Started: what ParseWithNewParserAsync did under the gate
        private enum NewParserOutcome { Done, Fallback, Stale, AlreadyCurrent, Started }

        /// <summary>What ParseWithNewParserAsync did, and the parse to await (null for Stale).</summary>
        private readonly struct NewParse
        {
            internal NewParse(NewParserOutcome outcome, JoinableTask<bool> parse)
            {
                Outcome = outcome;
                Parse = parse;
            }
            internal NewParserOutcome Outcome { get; }
            internal JoinableTask<bool> Parse { get; }
        }

        // On the new path the colors come on demand from the token source of the latest parsed
        // version: a TreeTokenSource after a successful new parse; no old-lexer fallback: the lexer-only source of
        // the new lexer (TreeTokenSource.LexOnly) after a failed parse or an exception of the tree source. Source and
        // snapshot are published together as one immutable object, so GetClassificationSpans (UI thread) reads a consistent pair
        // without _ideGate. Null on the old path.
        private sealed class InstalledSource
        {
            internal InstalledSource(IXsTokenSource source, ITextSnapshot snapshot, SourceKind kind)
            {
                Source = source;
                Snapshot = snapshot;
                Kind = kind;
            }
            internal readonly IXsTokenSource Source;
            internal readonly ITextSnapshot Snapshot;
            internal readonly SourceKind Kind;
            // the lexer-only source of the same version after the tree source threw (set once)
            internal InstalledSource Replacement;
            internal InstalledSource Effective => System.Threading.Volatile.Read(ref Replacement) ?? this;
            // The matcher source that replaced this pending tree source of the same version (SwapUdcSource; set once)
            internal InstalledSource Swapped;
            // This source, or the one that replaced it after its UDC rules were built; the line flags, the identifier index
            // and the color cost of a version follow the swap
            internal InstalledSource Latest
            {
                get
                {
                    var source = this;
                    InstalledSource next;
                    while ((next = System.Threading.Volatile.Read(ref source.Swapped)) != null)
                    {
                        source = next;
                    }
                    return source;
                }
            }
            // The new lexer's one-line lex of this version (NewPathSources.LazyLineLexer, its lexer-only source built on the
            // first call), the seam's fallback after an exception of a tree source; set once
            internal LineLexer LexOnlyLines;
            // The color cost of this version in Stopwatch ticks (install, region walk, lazy line-state and
            // identifier builds, GetClassificationSpans calls; for a lexer-only version its lex) and its UI-thread share;
            // written with Interlocked from the parse thread and the UI thread, reported once when the version is superseded
            internal long CostTicks;
            internal long CostUiTicks;
            internal long LazyLexTicks;     // the part of CostTicks that is lazy whole-file lexes of XDocument
            internal int LazyLexAtInstall;
            internal int CostFlushed;
            // The lexer regions of this version computed from its tree source (set once by AfterInstall), the base of the
            // next version's incremental region walk; null when they came from another source or are not computed yet
            internal LexerRegionSet Regions;
        }
        private InstalledSource _installed;
        // The incremental lexer region derivations of this buffer; every RegionCheckInterval-th one is compared with a
        // whole-file walk (checked, and how many differed: regioncheck= on the Colors source=tree line)
        private int _regionDerivations;
        private int _regionChecks;
        private int _regionMismatches;
#if DEBUG
        private const int RegionCheckInterval = 1;
#else
        private const int RegionCheckInterval = 64;
#endif
        private int _treeExceptionLogged;
        // The failed versions of this buffer are logged with their cause once per buffer (lexonly= counts them all)
        private int _lexOnlyLogged;
        // The cause of the last failure of the new path (NoteNewPathFailure), for that log line
        private volatile string _failureCause;
        // The lexer-only source of the version served before the first install (GetTokenSource at document open)
        private readonly VersionCache _beforeInstall = new VersionCache();
        private int _lazyLexCount;
        // The token seam counters of this buffer (oldlex=, linelex= on the new-parser line) and the
        // buffer's number in the log (buffer=), so that --analyze-vs-log can take each buffer's last value
        private readonly TokenSeamCounters _seamCounters = new TokenSeamCounters();
        private static int s_classifierCount;
        private readonly int _classifierId = System.Threading.Interlocked.Increment(ref s_classifierCount);
        // The time of the last ClassifyBuffer (old lex plus build), logged as colors= on the old-parser line
        private double _lastClassifyMs;
        // lazy lex ticks {all, UI} of versions that are not installed yet, by version number (ChargeLazyLex); lock on the dictionary
        private readonly Dictionary<int, long[]> _pendingLazy = new Dictionary<int, long[]>();

        #endregion

        /// <summary>
        /// Raised after every ParseAsync with the snapshot it parsed: its entities are known (the keystroke replay waits for it, the
        /// inlay hints request their tags again).
        /// </summary>
        internal event EventHandler<ITextSnapshot> ParseCompleted;

        #region Properties

        public bool IsFoxPro
        {
            get
            {
                if (_file == null)
                    return false;
                if (_file.Project == null)
                    return false;
                return _file.Project.ParseOptions.Dialect == XDialect.FoxPro;
            }
        }
        public ITextSnapshot Snapshot
        {
            get
            {
                var xdoc = GetDocument();
                if (xdoc != null)
                    return xdoc.SnapShot;
                return null;
            }
        }
        public SourceWalker SourceWalker => _sourceWalker;

        #endregion


        /// <summary>
        /// Initializes a new instance of the <see cref="XSharpClassifier"/> class.
        /// </summary>
        /// <param name="registry">Classification registry.</param>

        internal XSharpClassifier(ITextBuffer buffer, IClassificationTypeRegistryService registry, ITextDocumentFactoryService _)
        {
            XFile file = null;
            this._buffer = buffer;
            if (buffer.Properties.ContainsProperty(typeof(XFile)))
            {
                file = buffer.GetFile();
            }
            if (file == null)
            {
                return;
            }
            _file = file;
            // we do not check for the existence of the XDocument here.
            // The classifier may be called before the XDocument was created
            //
            _lineState = new XSharpLineState();
            _lineKeywords = new XSharpLineKeywords();
            // Initialize our background workers
            _buffer.Changed += Buffer_Changed;

            if (xsharpKeywordType == null)
            {
                // These fields are static so only initialize the first time
                xsharpKeywordType = registry.GetClassificationType(PredefinedClassificationTypeNames.Keyword);
                xsharpIdentifierType = registry.GetClassificationType(PredefinedClassificationTypeNames.Identifier);
                xsharpCommentType = registry.GetClassificationType(PredefinedClassificationTypeNames.Comment);
                xsharpOperatorType = registry.GetClassificationType(PredefinedClassificationTypeNames.Operator);
                xsharpPPType = registry.GetClassificationType(PredefinedClassificationTypeNames.PreprocessorKeyword);
                xsharpNumberType = registry.GetClassificationType(PredefinedClassificationTypeNames.Number);
                xsharpStringType = registry.GetClassificationType(PredefinedClassificationTypeNames.String);
                xsharpInactiveType = registry.GetClassificationType(PredefinedClassificationTypeNames.ExcludedCode);
                xsharpLiteralType = registry.GetClassificationType(PredefinedClassificationTypeNames.Literal);
                xsharpTextType = registry.GetClassificationType(ColorizerConstants.XSharpTextEndTextFormat);
                xsharpRegionStart = registry.GetClassificationType(ColorizerConstants.XSharpRegionStartFormat);
                xsharpRegionStop = registry.GetClassificationType(ColorizerConstants.XSharpRegionStopFormat);
            }
            // Run a synchronous scan to set the initial buffer colors
            _sourceWalker = new SourceWalker(file);
            // The UDC header layer of the dialect is built in the background when its first document opens
            if (_sourceWalker.UsesNewParser())
            {
                WarmUdcHeader();
            }
            // On the new path the first full parse below (LexAsync, run synchronously) installs the colors of the
            // first version, so the file is colored before its first paint; no full lex here. In brake mode that LexAsync
            // installs the lexer-only source (entity parsing off) or does nothing (colorization off); the old lexer only on the
            // old path
            if (Mode() == ClassifierMode.Old)
            {
                ClassifyBuffer();
            }
            _first = false;
            // start the model builder to do build a code model and the regions asynchronously
            ThreadHelper.JoinableTaskFactory.Run(async delegate
            {
                var x = await ThreadHelper.JoinableTaskFactory.RunAsync(LexAsync);
            });

        }

        #region Lexer Methods

        private void Buffer_Changed(object sender, TextContentChangedEventArgs e)
        {
            if (!IsLexing)
            {
                if (!IsStarted)
                {
                    IsStarted = true;
                    _ = ThreadHelper.JoinableTaskFactory.StartOnIdleShim(StartLex,VsTaskRunContext.UIThreadIdlePriority);
                }
            }
            else
            {
                Debug("Buffer_Changed: Suppress lexing because classifier is active");
            }
    }

#pragma warning disable VSTHRD100 // Avoid async void methods
        public async void StartLex()
#pragma warning restore VSTHRD100 // Avoid async void methods
        {
            await LexAsync();
        }

        private XDocument GetDocument()
        {
            lock (gate)
            {
                if (_document == null)
                {
                    _document = _buffer.GetDocument();
                }
            }
            return _document;
        }
        internal async Task<XSharpLineKeywords> GetLineKeywordsAsync()
        {
            try
            {
                _needsKeywords = true;
                var _ = await LexAsync();
                if (System.Threading.Volatile.Read(ref _installed) != null)
                {
                    // New path: no BuildColorClassifications per version; the keywords come from the lazily lexed tokens
                    BuildLineKeywords();
                }
                return _lineKeywords;
            }
            finally
            {
                _needsKeywords = false;
            }
        }

        public async Task ForceClassifyAsync()
        {
            forceRepaint = true;
            var _ = await LexAsync();
        }
        public async Task ClassifyWhenNeededAsync()
        {
            XDocument xDocument = GetDocument();
            if (!IsLexing)
            {
                if (xDocument == null || xDocument.SnapShot.Version != _buffer.CurrentSnapshot.Version)
                {
                    var _ = await LexAsync();
                }
            }
        }
        private async Task<bool> LexAsync()
        {
            var success = false;
            //await TaskScheduler.Default;
            try
            {
                IsLexing = true;
                var step = NewPathSources.LexStepOf(Mode(), XEditorSettings.DisableSyntaxHighlighting);
                if (step == LexStep.TreeParse)
                {
                    // No full lex; ParseAsync installs the version's token source
                    success = PrepareTreeVersion();
                }
                else if (step == LexStep.BrakeInstall)
                {
                    // The lazy version and its lexer-only source; success stays false, so no ParseAsync
                    PrepareTreeVersion();
                    BrakeInstall();
                }
                else if (step == LexStep.Nothing)
                {
                    // Colorization off on the new path: no colors, no parse, no old lexer, no document created;
                    // the new version of an existing document (the box ticked while the file was open) is prepared lazily, so that
                    // its whole-file accessors read the lexer-only list (MaterializeTokens → BrakeTokens) and oldlex stays
                    // attached; an installed source is not dropped (it keeps its colors until the box is unticked)
                    if (NewPathSources.PreparesVersion(step, GetDocument() != null))
                    {
                        PrepareTreeVersion();
                    }
                }
                else
                {
                    success = ClassifyBuffer();
                    // the stored spans of ClassifyBuffer color the buffer again (after the new path was switched off)
                    var leaving = System.Threading.Interlocked.Exchange(ref _installed, null);
                    if (leaving != null)
                    {
                        // Back on the old path, also for a version ClassifyBuffer did not lex again
                        GetDocument()?.SetOldLexCounter(null);
                        FlushColorCost(leaving, System.Threading.Volatile.Read(ref _lazyLexCount));
                    }
                }
            }
            catch (Exception ex)
            {
                Logger.Exception(ex, "LexAsync");
            }
            finally
            {
                IsLexing = false;
                IsStarted = false;
                if (success)
                {
                    success = await ParseAsync();
                }
            }
            return success;
        }
        public void Parse()
        {
            XDocument xDocument = GetDocument();
            if (xDocument != null)
            {
                ThreadHelper.JoinableTaskFactory.Run(async delegate
                {
                    await ThreadHelper.JoinableTaskFactory.RunAsync(ParseAsync);
                });
            }
        }

        private bool ClassifyBuffer()
        {
            bool result = false;
            if (XEditorSettings.DisableSyntaxHighlighting)
                return result;
            var snapshot = _buffer.CurrentSnapshot;
            XDocument xDocument = GetDocument();
            var classifyWatch = System.Diagnostics.Stopwatch.StartNew();
            if (xDocument == null || xDocument.SnapShot.Version != snapshot.Version || forceRepaint)
            {
                _lineState = new XSharpLineState();
                _lineKeywords = new XSharpLineKeywords();
                Debug("Starting classify at {0}, version {1}", DateTime.Now, snapshot.Version.ToString());
                var text = snapshot.GetText();
                var tokenstream = _sourceWalker.Lex(text);
                lock (gate)
                {
                    var tokens = tokenstream.GetTokens();
                    _lexedText = text;
                    _lexedSnapshot = snapshot;
                    _lexGeneration++;
                    if (xDocument == null)
                    {
                        xDocument = new XDocument(_buffer, tokens, snapshot);
                        _buffer.Properties[typeof(XDocument)] = xDocument;
                    }
                    else
                    {
                        xDocument.Clear();
                        xDocument.SetTokens(tokens, snapshot);
                    }
                    xDocument.SetState(_lineState, snapshot);
                }
            }
            BuildColorClassifications();
            System.Threading.Volatile.Write(ref _lastClassifyMs, classifyWatch.Elapsed.TotalMilliseconds);
            Debug("Ending classify at {0}, version {1}", DateTime.Now, snapshot.Version.ToString());
            forceRepaint = false;
            result = true;
            return result;
        }

        /// <summary>
        /// The parse may install colors: syntax highlighting and entity parsing on. The install after a new parse
        /// and the lexer-only install of a failed version check it, so a Parse() with highlighting off colors nothing (as the old
        /// path's ClassifyBuffer).
        /// </summary>
        private static bool ColorsFromParse()
        {
            return !TokenBridge.BrakeSet();
        }

        /// <summary>
        /// The classifier's mode, read per call (the check boxes can change while the file is open): tree
        /// (<see cref="ClassifierMode.Tree"/>), brake (<see cref="BrakeMode"/>) or old. Touches no XSharp.Syntax.Ide type.
        /// </summary>
        private ClassifierMode Mode()
        {
            if (_sourceWalker == null)
                return ClassifierMode.Old;
            return NewPathSources.ModeOf(_sourceWalker.UsesNewParser(), XSettings.DisableEntityParsing, XEditorSettings.DisableSyntaxHighlighting);
        }

        /// <summary>
        /// Brake mode: the new path (option on, supported dialect) with Disable Entity Parsing or Disable
        /// Syntax Colorization ticked. No parse; colors, if any, from the new lexer's lexer-only view. Touches no
        /// XSharp.Syntax.Ide type.
        /// </summary>
        private bool BrakeMode()
        {
            return Mode() == ClassifierMode.Brake;
        }

        /// <summary>
        /// The brake lex of the document's version (entity parsing off, highlighting on): its lexer-only source
        /// installed unless that version (or a newer one) is installed already; the installed version itself keeps its source
        /// (a tree source of the version the box was ticked on, or the forced repaint of PrepareTreeVersion).
        /// </summary>
        private void BrakeInstall()
        {
            var snapshot = GetDocument()?.SnapShot;
            if (snapshot == null)
                return;
            var installed = System.Threading.Volatile.Read(ref _installed);
            if (NewPathSources.NeedsBrakeInstall(installed != null, installed?.Snapshot.TextBuffer, installed == null ? -1 : installed.Snapshot.Version.VersionNumber,
                snapshot.TextBuffer, snapshot.Version.VersionNumber))
            {
                InstallBrakeSource(snapshot);
            }
        }

        /// <summary>
        /// New path: makes the buffer's current snapshot the version of the XDocument without
        /// lexing it. Its tokens are lexed on the first access of a whole-file accessor (MaterializeTokens); its line flags
        /// come from the version's token source once ParseAsync installed it, provisionally from the latest installed source
        /// before (PendingFlags), never from a lex.
        /// </summary>
        private bool PrepareTreeVersion()
        {
            var snapshot = _buffer.CurrentSnapshot;
            XDocument xDocument = GetDocument();
            if (xDocument == null || xDocument.SnapShot.Version != snapshot.Version)
            {
                Debug("Starting lazy version at {0}, version {1}", DateTime.Now, snapshot.Version.ToString());
                var lineState = new XSharpLineState();
                lock (gate)
                {
                    _lineState = lineState;
                    _lineKeywords = new XSharpLineKeywords();
                    if (xDocument == null)
                    {
                        xDocument = new XDocument(_buffer, new List<IToken>(), snapshot);
                        _buffer.Properties[typeof(XDocument)] = xDocument;
                        _document = xDocument;
                    }
                    lineState.SetProvider((int line, out bool final) => PendingFlags(snapshot, line, out final));
                    // A lazy version is a new generation; its later materialization (same version, same lex) is not
                    _lexGeneration++;
                    xDocument.SetLazy(snapshot, lineState, MaterializeTokens);
                    // The document-token reads of the new-path version are counted as oldlex
                    xDocument.SetOldLexCounter(_seamCounters.CountOldLex);
                }
            }
            else if (forceRepaint)
            {
                // the colors of the tree do not change for the same version: paint them again
                var installed = System.Threading.Volatile.Read(ref _installed);
                if (installed != null)
                {
                    RaiseClassificationChanged(installed.Snapshot, null);
                }
            }
            forceRepaint = false;
            return true;
        }

        /// <summary>
        /// The lazy whole-file lex of a new-path version (XDocument.EnsureTokens): the tokens, the tokens per line and
        /// the identifiers, as BuildColorClassifications stores them. Counted and logged.
        /// No old-lexer fallback: the list is the token bridge's (TokenBridge.Lex: the new parser's whole-file
        /// list, the lexer-only list when that parse crashes), the one-line lex the new lexer's (NewPathSources.LazyLineLexer).
        /// Only on the new path (XDocument.SetLazy, PrepareTreeVersion).
        /// </summary>
        private void MaterializeTokens(XDocument xDocument, ITextSnapshot snapshot)
        {
            var watch = System.Diagnostics.Stopwatch.StartNew();
            var text = snapshot.GetText();
            int version = snapshot.Version.VersionNumber;
            // Brake mode never parses: the lexer-only list of the version, not the token bridge
            var tokens = BrakeMode() ? BrakeTokens(snapshot, text) : TokenBridge.Lex(_file, text);
            var source = new LexerTokenSource(tokens, text, version, NewPathSources.LazyLineLexer(() => LexOnlyLines(text, version)));
            var result = new ColorResult();
            ColorCore.ClassifyAll(source, IsFoxPro, XEditorSettings.DisableRegions, true, result);
            var lineTokens = new Dictionary<int, IList<IToken>>(snapshot.LineCount);
            var ids = new Dictionary<string, IList<IToken>>(StringComparer.OrdinalIgnoreCase);
            var identifiers = result.IdentifierPieces;
            int nextId = 0;
            int nextIdentifier = identifiers.Count > 0 ? identifiers[0] : -1;
            List<IToken> currentLine = null;
            int lastLine = -1;
            for (var iToken = 0; iToken < tokens.Count; iToken++)
            {
                var token = tokens[iToken];
                if (iToken == nextIdentifier)
                {
                    if (!ids.TryGetValue(token.Text, out var list))
                    {
                        list = new List<IToken>();
                        ids.Add(token.Text, list);
                    }
                    list.Add(token);
                    nextId++;
                    nextIdentifier = nextId < identifiers.Count ? identifiers[nextId] : -1;
                }
                var line = token.Line - 1;
                if (token.Line != lastLine)
                {
                    lastLine = token.Line;
                    if (!lineTokens.ContainsKey(line))
                    {
                        currentLine = new List<IToken>();
                        lineTokens.Add(line, currentLine);
                    }
                }
                currentLine.Add(token);
            }
            var stored = xDocument.SetMaterialized(snapshot, tokens, lineTokens, ids);
            var count = System.Threading.Interlocked.Increment(ref _lazyLexCount);
            ChargeLazyLex(snapshot, watch.ElapsedTicks);
            // who still reads the whole-file accessors: the first
            // frame outside XDocument and this method, per lex; the whole stack for the first 3 per buffer
            // (OldLexProbe.FirstCaller: the same probe logs the first counted document-token read, oldlex)
            var caller = OldLexProbe.FirstCaller(new System.Diagnostics.StackTrace(1, false),
                method => method.DeclaringType == typeof(XDocument) || method.Name == nameof(MaterializeTokens));
            Logger.Information(FormattableString.Invariant($"XSharpClassifier.Colors lazy full lex v={snapshot.Version.VersionNumber} ms={watch.Elapsed.TotalMilliseconds:F3} stored={stored} count={count} ui={ThreadHelper.CheckAccess()} caller={caller} tid={GetCurrentThreadId()}"));
            if (count <= 3)
            {
                Logger.Information("XSharpClassifier.Colors lazy full lex caller: " + Environment.StackTrace);
            }
        }

        /// <summary>
        /// The whole-file list of <paramref name="snapshot"/> in brake mode: the tokens of its installed
        /// lexer-only source, else of its lexer-only source from the before-install cache (built and counted once per version; the brake
        /// install of the same version takes it from there). No parse, no token bridge. Its own method: new path only.
        /// </summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        private IList<IToken> BrakeTokens(ITextSnapshot snapshot, string text)
        {
            var installed = System.Threading.Volatile.Read(ref _installed)?.Effective;
            if (installed != null && installed.Snapshot == snapshot && installed.Kind == SourceKind.LexOnly)
                return NewPathSources.LexOnlyTokens(installed.Source);
            return NewPathSources.LexOnlyTokens(BrakeSource(snapshot, () => text));
        }

        /// <summary>The lexer-only source of <paramref name="snapshot"/> for brake mode (NewPathSources.BrakeInstallSource
        /// over the before-install cache: counted once per version).</summary>
        private IXsTokenSource BrakeSource(ITextSnapshot snapshot, Func<string> text)
        {
            int version = snapshot.Version.VersionNumber;
            NewParseOptions(out var path, out var dialect, out var values);
            return NewPathSources.BrakeInstallSource(_beforeInstall, snapshot.TextBuffer, version, text, path, dialect, values, _seamCounters,
                LexOnlyLog(version));
        }

        /// <summary>
        /// The line flags of a version whose token source is not installed yet (XSharpLineState provider):
        /// provisional flags from the latest installed source, at the line that holds the same line start there (as the
        /// colors of a newer snapshot); final from the version's own source once it is installed. Never lexes.
        /// </summary>
        private LineFlags PendingFlags(ITextSnapshot snapshot, int line, out bool final)
        {
            final = false;
            try
            {
                var installed = System.Threading.Volatile.Read(ref _installed);
                if (installed == null || installed.Snapshot.TextBuffer != snapshot.TextBuffer)
                    return LineFlags.None;
                if (installed.Snapshot == snapshot)
                {
                    final = true;
                    return SourceFlags(installed, line);
                }
                if (line < 0 || line >= snapshot.LineCount)
                    return LineFlags.None;
                // also for a superseded version (its install was refused): the line is translated forward then
                var start = snapshot.GetLineFromLineNumber(line).Start.TranslateTo(installed.Snapshot, PointTrackingMode.Negative);
                return SourceFlags(installed, start.GetContainingLine().LineNumber);
            }
            catch (Exception e)
            {
                Logger.Exception(e, "XSharpClassifier.PendingFlags");
                return LineFlags.None;
            }
        }

        /// <summary>
        /// New path: the line keywords of the current version (formatting), from the token source of the
        /// document's version (GetTokenSource, the installed source shifted to it), no longer from the lazily lexed tokens.
        /// </summary>
        private void BuildLineKeywords()
        {
            var xDocument = GetDocument();
            if (xDocument == null)
                return;
            var source = GetTokenSource(xDocument.SnapShot);
            _lineKeywords = new XSharpLineKeywords();
            RuleStack = new Stack<XFormattingRule>();
            foreach (var (line, keyword) in LineTokenConsumers.LineKeywords(source))
            {
                addKw(keyword, line);
            }
        }

        internal void TriggerRepaint(ITextSnapshot snapshot)
        {
            if (ClassificationChanged != null)
            {
                Logger.Information("-->> XSharpClassifier.triggerRepaint()");
                if (snapshot != null && _buffer?.CurrentSnapshot != null)
                {
                    // tell the editor that we have new info
                    if (!_first)
                    {
                        ClassificationChanged(this, new ClassificationChangedEventArgs(
                                new SnapshotSpan(snapshot, Span.FromBounds(0, snapshot.Length))));
                    }
                }
                Logger.Information("<<-- XSharpClassifier.triggerRepaint()");
            }
        }

#endregion

#region Parser Methods

        private async Task<bool> ParseAsync()
        {
            if (XSettings.DisableEntityParsing)
                return false;
            // Brake mode never parses (Parse() from CompletionXmlDoc too) and raises no ParseCompleted
            if (!NewPathSources.MayParse(Mode()))
                return false;
            if (IsLexing)
                return false;
            await TaskScheduler.Current;
            var snapshot = _buffer.CurrentSnapshot;
            var xDocument = GetDocument();
            if (xDocument == null) // should not happen
                return false;
            // The lex generation of the tokens this call parses, read with their snapshot under the gate that the
            // lex writes both under, so a generation names exactly one lexed version
            long generation;
            ITextSnapshot lexed;
            lock (gate)
            {
                generation = _lexGeneration;
                lexed = xDocument.SnapShot;
            }
            if (lexed != snapshot)
            {
                Logger.Information($"XSharpClassifier.ParseAsync() aborted because snapshot is version {lexed.Version} and buffer has version {snapshot.Version}");
                return false;
            }
            Logger.Information("-->> XSharpClassifier.ParseAsync()");
            // Note this runs in the background
            // (a lazy version has no tokens yet; reading Tokens would lex it)
            if (xDocument.IsLazy || xDocument.Tokens != null)
            {
                Debug("Starting model build  at {0}, version {1}", DateTime.Now, snapshot.Version.ToString());
                _sourceWalker.SaveToDisk = true;
                if (!_sourceWalker.UsesNewParser())
                {
                    return await ParseOldPathOnceAsync(snapshot, xDocument, generation);
                }
                return await ParseNewPathAsync(snapshot);
            }
            Logger.Information("<<-- XSharpClassifier.ParseAsync()");
            ParseCompleted?.Invoke(this, snapshot);
            return true;
        }

        /// <summary>
        /// The new path of ParseAsync. The call that hands a version over under _ideGate runs the rest (convert, apply, or the
        /// lexer-only install of a failed version) as a JoinableTask and returns its result; a second call of that version under the same IdeDocumentState
        /// (AlreadyCurrent) awaits that task instead of returning before it is done (Parse() from
        /// CompletionXmlDoc reads FindEntity right after it). Joined, so a UI-thread Parse() runs the task's UI work (line
        /// separators) while it waits. It does not raise ParseCompleted (the task raises it once). When the awaited
        /// parse failed, the second call parses the version itself (HandedOverParse does not join a failed parse).
        /// </summary>
        private async Task<bool> ParseNewPathAsync(ITextSnapshot snapshot)
        {
            for (var attempt = 0; ; attempt++)
            {
                var take = await ParseWithNewParserAsync(snapshot);
                if (take.Outcome == NewParserOutcome.Stale)
                {
                    Logger.Information($"XSharpClassifier.ParseAsync() aborted because version {snapshot.Version} was superseded while it waited");
                    return false;
                }
                if (take.Outcome != NewParserOutcome.AlreadyCurrent)
                {
                    return await take.Parse;
                }
                var watch = System.Diagnostics.Stopwatch.StartNew();
                try
                {
                    var result = await take.Parse;
                    Logger.Information(FormattableString.Invariant($"XSharpClassifier.ParseAsync new parser v={snapshot.Version.VersionNumber} already current waited={watch.Elapsed.TotalMilliseconds:F3} result={result}"));
                    Logger.Information("<<-- XSharpClassifier.ParseAsync()");
                    return result;
                }
                catch (Exception e) when (attempt == 0)
                {
                    // the call that started it gets (and reports) the exception; this one parses the version again
                    Logger.Information(FormattableString.Invariant($"XSharpClassifier.ParseAsync new parser v={snapshot.Version.VersionNumber} parse of another call failed ({e.GetType().Name}), parsing again"));
                }
            }
        }

        /// <summary>
        /// The end of a new-path parse: the results into the document, regions, and ParseCompleted. No old-lexer fallback.
        /// After a failure (Fallback) the lexer-only source of the version is installed for its colors
        /// (InstallLexOnlySource) and no model is applied: the code model, the entities, the line separators and the parser
        /// regions stay those of the last good version (not shifted); ParseCompleted is raised as after a success.
        /// </summary>
        private Task<bool> FinishNewPathAsync(ITextSnapshot snapshot, NewParserOutcome outcome)
        {
            if (outcome != NewParserOutcome.Done)
            {
                if (ColorsFromParse())
                {
                    // Never the previous tree's colors for a failed version
                    InstallLexOnlySource(snapshot);
                }
            }
            else
            {
                ApplyParseResults(snapshot);
            }
            Logger.Information("<<-- XSharpClassifier.ParseAsync()");
            ParseCompleted?.Invoke(this, snapshot);
            return Task.FromResult(true);
        }

        /// <summary>
        /// Installs the lexer-only source of a version the new parser failed on (its parse, the tree's token
        /// view, or the conversion or apply), counted as lexonly, then the region walk, line flags and whole-buffer repaint of
        /// AfterInstall as after a tree install. The first one of the buffer is logged with the cause; a lexer exception is logged
        /// and leaves the colors as they are. A version older than the installed one is not installed. Its own method: new path
        /// only.
        /// </summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        private void InstallLexOnlySource(ITextSnapshot snapshot)
        {
            int version = snapshot.Version.VersionNumber;
            try
            {
                var watch = System.Diagnostics.Stopwatch.StartNew();
                var installed = new InstalledSource(LexOnlyVersion(snapshot.GetText(), version), snapshot, SourceKind.LexOnly);
                if (System.Threading.Interlocked.Exchange(ref _lexOnlyLogged, 1) == 0)
                {
                    Logger.Information(FormattableString.Invariant($"XSharpClassifier.Colors source=lexonly v={version} first failed version of buffer={_classifierId} {_file?.FullPath}: {_failureCause}"));
                }
                if (!Install(installed, out var previous))
                {
                    Logger.Information(FormattableString.Invariant($"XSharpClassifier.Colors lexonly source v={version} not installed: a newer version is installed"));
                    return;
                }
                var installMs = watch.Elapsed.TotalMilliseconds;
                AddCost(installed, watch.ElapsedTicks);
                AfterInstall(installed, previous, false, null, -1, 0, installMs);
                Logger.Information(FormattableString.Invariant($"XSharpClassifier.ParseAsync lexonly v={version} model kept lexonly={TokenSeamCounters.LexOnly} buffer={_classifierId} tid={GetCurrentThreadId()}"));
            }
            catch (Exception e)
            {
                Logger.Exception(e, "XSharpClassifier.InstallLexOnlySource: version " + version.ToString() + " keeps the colors it has");
            }
        }

        /// <summary>
        /// The brake install of a version (entity parsing off, highlighting on): its lexer-only source (from
        /// the before-install cache when a consumer built it first, so counted once as lexonly), then the region walk, line flags and
        /// whole-buffer repaint of AfterInstall, as InstallLexOnlySource does after a failed parse but without failure semantics
        /// (no "first failed version" line, no cause, no NoteFallback). Logged once per installed version with reason=brake. A
        /// lexer exception is logged and leaves the colors as they are. Its own method: new path only.
        /// </summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        private void InstallBrakeSource(ITextSnapshot snapshot)
        {
            int version = snapshot.Version.VersionNumber;
            try
            {
                var watch = System.Diagnostics.Stopwatch.StartNew();
                var installed = new InstalledSource(BrakeSource(snapshot, snapshot.GetText), snapshot, SourceKind.LexOnly);
                if (!Install(installed, out var previous))
                {
                    Logger.Information(FormattableString.Invariant($"XSharpClassifier.Colors lexonly source v={version} not installed: a newer version is installed"));
                    return;
                }
                var installMs = watch.Elapsed.TotalMilliseconds;
                AddCost(installed, watch.ElapsedTicks);
                AfterInstall(installed, previous, false, null, -1, 0, installMs);
                Logger.Information(FormattableString.Invariant($"XSharpClassifier.Colors source=lexonly v={version} reason=brake lexonly={TokenSeamCounters.LexOnly} buffer={_classifierId} tid={GetCurrentThreadId()}"));
            }
            catch (Exception e)
            {
                Logger.Exception(e, "XSharpClassifier.InstallBrakeSource: version " + version.ToString() + " keeps the colors it has");
            }
        }

        /// <summary>
        /// A failure of the new path for this buffer (the parse, the tree's token view, the conversion or apply): counted and
        /// logged once per file by SourceWalker.NoteFallback (NewParserFallbacks), kept as the cause of the lexer-only log line.
        /// </summary>
        private void NoteNewPathFailure(string reason)
        {
            _failureCause = reason;
            _sourceWalker.NoteFallback(reason);
        }

        /// <summary>
        /// Option off: XsParser parses a lex generation once. LexAsync and Parse() both run ParseAsync for one version
        /// (and LexAsync also when ClassifyBuffer did not lex again), which ran ParseBlocks and its side effects twice.
        /// A second caller of the generation awaits the parse that is running or done and returns after it, so Parse() still
        /// returns with the results in place (CompletionXmlDoc reads FindEntity right after it); it does not raise
        /// ParseCompleted again (the parse raised it once). A caller of a newer generation (a new version, or a forced lex of
        /// the same version after a project switch) parses as before. The parse is a JoinableTask: a waiter on the UI thread
        /// (Parse() in JTF.Run) joins it, as its side effects need the UI thread (LineSeparatorManager.Repaint runs JTF.Run
        /// from the parse thread); a plain Task would deadlock there. When the awaited parse of another caller failed, this
        /// caller parses itself, as every caller did before; a failed parse is not taken as done, so the next call parses too.
        /// </summary>
        private async Task<bool> ParseOldPathOnceAsync(ITextSnapshot snapshot, XDocument xDocument, long generation)
        {
            var parse = _oldParses.Take(generation, () => StartOldParse(snapshot, xDocument), out var started);
            if (!started)
            {
                try
                {
                    var result = await parse;
                    Logger.Information(FormattableString.Invariant($"XSharpClassifier.ParseAsync old parser v={snapshot.Version.VersionNumber} already current"));
                    Logger.Information("<<-- XSharpClassifier.ParseAsync()");
                    return result;
                }
                catch (Exception e)
                {
                    // the caller that started it gets (and reports) the exception; this one parses the generation again
                    Logger.Information(FormattableString.Invariant($"XSharpClassifier.ParseAsync old parser v={snapshot.Version.VersionNumber} parse of another call failed ({e.GetType().Name}), parsing again"));
                    parse = _oldParses.Take(generation, () => StartOldParse(snapshot, xDocument), out _);
                }
            }
            return await parse;
        }

        /// <summary>The option-off parse of one generation. Called under the lock of OncePerGeneration.Take: it only
        /// starts the work, which runs after the switch to the thread pool (where ParseAsync ran it before).</summary>
        private JoinableTask<bool> StartOldParse(ITextSnapshot snapshot, XDocument xDocument)
        {
            // every caller that takes it from OncePerGeneration awaits it (ParseOldPathOnceAsync)
#pragma warning disable VSSDK007 // Await/join tasks created from ThreadHelper.JoinableTaskFactory.RunAsync
            return ThreadHelper.JoinableTaskFactory.RunAsync(async () =>
#pragma warning restore VSSDK007
            {
                await TaskScheduler.Default.SwitchTo(alwaysYield: true);
                ParseWithXsParser(snapshot, xDocument);
                ApplyParseResults(snapshot);
                Logger.Information("<<-- XSharpClassifier.ParseAsync()");
                ParseCompleted?.Invoke(this, snapshot);
                return true;
            });
        }

        /// <summary>XsParser's parse of the document's tokens (the option-off path only: the new path has no XsParser fallback).</summary>
        private void ParseWithXsParser(ITextSnapshot snapshot, XDocument xDocument)
        {
            // Parse the source using the tokens that we have already
            // collected for the colorization
            var watch = System.Diagnostics.Stopwatch.StartNew();
            _sourceWalker.ParseBlocks(xDocument.Tokens);
            Logger.Information(FormattableString.Invariant($"XSharpClassifier.ParseAsync old parser v={snapshot.Version.VersionNumber} step={watch.Elapsed.TotalMilliseconds:F3} apply={_sourceWalker.LastApplyMs:F3} settypes={_sourceWalker.LastSetTypesMs:F3} save={_sourceWalker.LastSaveMs:F3} notify={_sourceWalker.LastNotifyMs:F3} colors={System.Threading.Volatile.Read(ref _lastClassifyMs):F3} tid={GetCurrentThreadId()} qpc={System.Diagnostics.Stopwatch.GetTimestamp()}"));
        }

        /// <summary>The parse's entities and blocks into the document, the line separators and the regions.</summary>
        private void ApplyParseResults(ITextSnapshot snapshot)
        {
            RegisterEntityBoundaries();
            var regionTags = BuildRegionTags(_sourceWalker.EntityList, _sourceWalker.BlockList, snapshot, xsharpRegionStart, xsharpRegionStop);
            lock (gate)
            {
                _parserRegions = regionTags.ToArray();
            }
            DoRepaintRegions();
            Debug("Ending model build  at {0}, version {1}", DateTime.Now, snapshot.Version.ToString());
        }

        /// <summary>
        /// The new parser for this buffer: the buffer's document brought to <paramref name="snapshot"/>,
        /// then the code model's lists and side effects (SourceWalker.ParseDocument).
        /// <list type="bullet">
        /// <item>Only the document update runs under _ideGate. The conversion and the side effects run outside it: a
        /// ContentsChanged client that waited for the UI thread would deadlock with a UI-thread Parse() waiting on the gate
        /// (the dropdown bar and the document outline only queue their UI work).</item>
        /// <item>Stale: a newer version was lexed while this call waited; its own ParseAsync brings the model there.</item>
        /// <item>Fallback: the new parser, the conversion or the side effects failed; this version gets the lexer-only colors and
        /// keeps the last model (counted, and logged once per file with the cause). No stay on XsParser.</item>
        /// <item>AlreadyCurrent: this version was handed over under the same state; the parse of that hand-over (running or
        /// done) to await. Started: this call handed it over; the parse it started (the rest of this list runs in
        /// it, as a JoinableTask).</item>
        /// </list>
        /// Its own method (and state machine), not inlined: with the option off, ParseAsync never loads XSharp.Syntax.Ide.
        /// </summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        private async Task<NewParse> ParseWithNewParserAsync(ITextSnapshot snapshot)
        {
            var total = System.Diagnostics.Stopwatch.StartNew();
            await _ideGate.WaitAsync();
            try
            {
                var xDocument = GetDocument();
                if (xDocument == null || xDocument.SnapShot != snapshot)
                {
                    return new NewParse(NewParserOutcome.Stale, null);
                }
                // The XsIdeDocument keeps the options it was created with; after a project switch (dropdown) or new
                // project options a new state parses this version in full with the current ones (also a forced lex of the same
                // version, which HandedOver would otherwise take as current)
                var project = _file?.Project;
                var optionsKey = _optionsKeys.KeyOf(project, project?.ParseOptions);
                if (_ideState == null || !optionsKey.SameAs(_ideState.OptionsKey))
                {
                    if (_ideState != null)
                    {
                        Logger.Information(FormattableString.Invariant($"XSharpClassifier.ParseAsync new parser v={snapshot.Version.VersionNumber} project or parse options changed: new document, full parse"));
                    }
                    _ideState = new IdeDocumentState(optionsKey);
                }
                // A failed parse of the hand-over is not joined, so this call parses the version again
                if (_ideState.HandedOver == snapshot && _newParses.TryJoin(_ideState, snapshot, out var running))
                {
                    return new NewParse(NewParserOutcome.AlreadyCurrent, running);
                }
                // the version the update starts from (its re-parsed range is relative to that version)
                var updateBase = _ideState.Snapshot;
                var result = UpdateIdeState(_ideState, snapshot);
                // Also after a failed update: the parse started here installs the lexer-only colors, a second caller awaits it
                _ideState.MarkHandedOver(snapshot);
                if (result != null)
                {
                    NoteUdcRules(snapshot, result);
                }
                if (result == null)
                {
                    // No stay on XsParser; the next version parses in full again (the failures counted for the log)
                    NoteNewPathFailure("the new parser failed for version " + snapshot.Version.VersionNumber.ToString() + " (failures in a row: "
                        + _ideState.Failures.ToString(System.Globalization.CultureInfo.InvariantCulture) + "): " + _ideState.LastFailure);
                }
                // the task reads the replaced state's parse under the gate, after Set below (it waits for the gate first)
                var replaced = new JoinableTask<bool>[1];
                var parse = StartNewParse(snapshot, result, updateBase, total, _ideState, replaced);
                replaced[0] = _newParses.Set(_ideState, snapshot, parse);
                return new NewParse(NewParserOutcome.Started, parse);
            }
            finally
            {
                _ideGate.Release();
            }
        }

        /// <summary>
        /// The update of <paramref name="state"/> to <paramref name="snapshot"/> (under _ideGate). On the UI thread
        /// (Parse() from a typing command) inside XsIdeDocument.CachedUdcRulesOnly, so the parse never builds UDC rules there; a
        /// rule set that is not cached leaves the result pending (NoteUdcRules starts its build). Its own method: new path only.
        /// </summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        private XSharp.Syntax.Ide.IdeParseResult UpdateIdeState(IdeDocumentState state, ITextSnapshot snapshot)
        {
            using (ThreadHelper.CheckAccess() ? XSharp.Syntax.Ide.XsIdeDocument.CachedUdcRulesOnly() : null)
            {
                return state.UpdateTo(snapshot, text => _sourceWalker.NewDocument(text, true, false));
            }
        }

        // The last version whose pending UDC rules a background build was started for (StartPendingUdcBuild)
        private int _udcRebuildVersion = -1;
        // How often the rebuild's full reparse is tried when ParseAsync returns before a hand-over
        private const int UdcReparseAttempts = 10;
        // The UDC rule-set failures logged so far, once per (path, message), process wide
        private static readonly System.Collections.Concurrent.ConcurrentDictionary<string, byte> s_udcFailuresLogged =
            new System.Collections.Concurrent.ConcurrentDictionary<string, byte>(StringComparer.Ordinal);
        // The dialect and option keys whose UDC header layer was warmed, process wide (WarmUdcHeader)
        private static readonly System.Collections.Concurrent.ConcurrentDictionary<string, byte> s_udcHeadersWarmed =
            new System.Collections.Concurrent.ConcurrentDictionary<string, byte>(StringComparer.Ordinal);

        /// <summary>
        /// A result whose UDC rule set failed is logged (once per path and message; the parse is lenient); a
        /// result whose rules are pending (a cached-only parse on the UI thread) starts their background build. Under _ideGate. Its
        /// own method: new path only.
        /// </summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        private void NoteUdcRules(ITextSnapshot snapshot, XSharp.Syntax.Ide.IdeParseResult result)
        {
            if (result.UdcRulesFailure != null)
            {
                LogUdcFailure(result.UdcRulesFailure);
            }
            if (result.UdcRulesPending)
            {
                StartPendingUdcBuild(snapshot, result);
            }
        }

        /// <summary>Logs a failed UDC rule-set build of this buffer's file once per (path, message).</summary>
        private void LogUdcFailure(string message)
        {
            var path = _file?.FullPath ?? "";
            if (s_udcFailuresLogged.Count < 1024 && s_udcFailuresLogged.TryAdd(path + "\0" + message, 0))
            {
                Logger.Information($"XSharpClassifier.Udc rules failed {path}: {message}");
            }
        }

        /// <summary>
        /// The UDC rules of <paramref name="result"/> were pending (a cached-only parse on the UI thread). Builds them
        /// on a thread-pool thread (UdcDocumentRules.EnsureBuilt), then, under _ideGate, makes the next update a full parse
        /// (IdeDocumentState.ForceFullParse) and parses the current snapshot again (off the UI thread, so it builds or finds the set
        /// and claims the UDC lines). Once per version. A build that fails (also a key latched before: a cached-only parse of it is
        /// pending) is logged once per (path, message) and ends there: no full parse, no new build for that version (the parse
        /// stays lenient). Called under _ideGate. Its own method: new path only.
        /// </summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        private void StartPendingUdcBuild(ITextSnapshot snapshot, XSharp.Syntax.Ide.IdeParseResult result)
        {
            int version = snapshot.Version.VersionNumber;
            var rules = XSharp.Syntax.Ide.UdcDocumentRules.Of(result);
            if (rules == null || _udcRebuildVersion == version)
                return;
            _udcRebuildVersion = version;
            Logger.Information(FormattableString.Invariant($"XSharpClassifier.Udc rules pending v={version}"));
            _ = Task.Run(async () =>
            {
                try
                {
                    var watch = System.Diagnostics.Stopwatch.StartNew();
                    try
                    {
                        rules.EnsureBuilt();
                    }
                    catch (Exception e)
                    {
                        // The parse stays lenient; the failure is latched per key, so nothing is built or parsed again for it
                        LogUdcFailure(e.Message);
                        return;
                    }
                    var ms = watch.Elapsed.TotalMilliseconds;
                    await ReparseInFullAsync(version, "Udc rules", FormattableString.Invariant($"ms={ms:F3}"));
                }
                catch (Exception e)
                {
                    Logger.Exception(e, "XSharpClassifier.StartPendingUdcBuild");
                }
            });
        }

        /// <summary>
        /// Makes the next update a full parse (IdeDocumentState.ForceFullParse, under _ideGate) and parses the current snapshot again,
        /// logged as "XSharpClassifier.&lt;what&gt; rebuilt v=&lt;version&gt; &lt;detail&gt;". ParseAsync returns early while a lex
        /// runs or when the lexed version is not the current one; the full reparse is done once a parse handed a version over after
        /// ForceFullParse (HandedOver set again). Until then retry, bounded (<see cref="UdcReparseAttempts"/>). Its own method: new path
        /// only (the pending UDC build; a saved include).
        /// </summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        private async Task ReparseInFullAsync(int version, string what, string detail)
        {
            await _ideGate.WaitAsync();
            try
            {
                _ideState?.ForceFullParse();
            }
            finally
            {
                _ideGate.Release();
            }
            Logger.Information(FormattableString.Invariant($"XSharpClassifier.{what} rebuilt v={version} {detail}"));
            for (int attempt = 1; ; attempt++)
            {
#pragma warning disable VSSDK007 // awaited right here
                await ThreadHelper.JoinableTaskFactory.RunAsync(ParseAsync);
#pragma warning restore VSSDK007
                bool reparsed;
                await _ideGate.WaitAsync();
                try
                {
                    reparsed = _ideState == null || _ideState.HandedOver != null;
                }
                finally
                {
                    _ideGate.Release();
                }
                if (reparsed)
                    break;
                if (attempt >= UdcReparseAttempts)
                {
                    Logger.Information(FormattableString.Invariant($"XSharpClassifier.{what} reparse v={version} not done after {attempt} attempts; the next parse is a full one"));
                    break;
                }
                Logger.Information(FormattableString.Invariant($"XSharpClassifier.{what} reparse v={version} attempt {attempt} returned early, retrying"));
                await Task.Delay(100 * attempt);
            }
        }

        /// <summary>
        /// A file this document includes was saved (IncludeSaveReparse): the document is parsed again in full, so its
        /// excluded code, UDC words and include squiggles follow the header. New path: a full reparse of the current snapshot
        /// (<see cref="ReparseInFullAsync"/>); old path: the buffer lexed (its preprocessor reads the include) and parsed again.
        /// </summary>
        internal async Task ReparseAfterIncludeSavedAsync()
        {
            try
            {
                if (_sourceWalker.UsesNewParser())
                {
                    await ReparseInFullAsync(_buffer.CurrentSnapshot.Version.VersionNumber, "Include saved", "");
                }
                else
                {
                    await ForceClassifyAsync();
                }
            }
            catch (Exception e)
            {
                Logger.Exception(e, "XSharpClassifier.ReparseAfterIncludeSavedAsync");
            }
        }

        /// <summary>
        /// Builds the UDC header layer of this buffer's dialect and project options in the background, once per
        /// dialect and options key per process, so that the first parse of a document needs only its file layer. Its own method: new
        /// path only (the classifier constructor calls it when the new parser is on).
        /// </summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        private void WarmUdcHeader()
        {
            try
            {
                // the options the parse uses (SourceWalker.NewDocument)
                var parseOptions = _sourceWalker?.ActiveParseOptions;
                if (parseOptions == null)
                    return;
                var dialect = parseOptions.Dialect.ToString();
                if (!s_udcHeadersWarmed.TryAdd(ParseOptionsKey.Describe(dialect, parseOptions.VsValues), 0))
                    return;
                var options = new XSharp.Syntax.Ide.IdeParseOptions
                {
                    Dialect = dialect,
                    VsValues = parseOptions.VsValues == null ? Array.Empty<string>() : parseOptions.VsValues.ToArray(),
                    SourcePath = _sourceWalker.SourcePath,
                };
                _ = XSharp.Syntax.Ide.XsIdeDocument.WarmUdcHeader(options);
                Logger.Information($"XSharpClassifier.Udc header warm-up {dialect} {options.SourcePath}");
            }
            catch (Exception e)
            {
                Logger.Exception(e, "XSharpClassifier.WarmUdcHeader");
            }
        }

        /// <summary>
        /// The rest of the new-path parse of a hand-over (convert and apply, or the fallback) as a JoinableTask, so the
        /// callers that await it can join it (a UI-thread Parse() runs its UI work). Called under _ideGate: it only starts the
        /// work, which runs after the switch to the thread pool. <paramref name="result"/> null: the new parser failed.
        /// A parse whose <paramref name="state"/> was replaced (project or options change) before it starts
        /// installing does not install, apply or raise ParseCompleted, and returns false (as a stale version; the new state's
        /// parse of the version brings the model there and raises it). A parse of a new state first waits for the replaced
        /// state's last parse (<paramref name="replaced"/>), so one that passed the check is never the last to apply; so does a
        /// parse of a version handed over again (the UDC rebuild's full reparse after the pending parse).
        /// </summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        private JoinableTask<bool> StartNewParse(ITextSnapshot snapshot, XSharp.Syntax.Ide.IdeParseResult result, ITextSnapshot updateBase,
            System.Diagnostics.Stopwatch total, IdeDocumentState state, JoinableTask<bool>[] replaced)
        {
            // every caller that takes it awaits it (ParseNewPathAsync)
#pragma warning disable VSSDK007 // Await/join tasks created from ThreadHelper.JoinableTaskFactory.RunAsync
            return ThreadHelper.JoinableTaskFactory.RunAsync(async () =>
#pragma warning restore VSSDK007
            {
                await TaskScheduler.Default.SwitchTo(alwaysYield: true);
                bool current;
                JoinableTask<bool> before;
                await _ideGate.WaitAsync();
                try
                {
                    current = _newParses.IsCurrentState(state);
                    before = replaced[0];
                }
                finally
                {
                    _ideGate.Release();
                }
                if (!current)
                {
                    Logger.Information(FormattableString.Invariant($"XSharpClassifier.ParseAsync new parser v={snapshot.Version.VersionNumber} skipped: its document was replaced (project or parse options changed)"));
                    return false;
                }
                if (before != null)
                {
                    try
                    {
                        // joined: the replaced parse may need the UI thread; it never waits for this one
                        await before;
                    }
                    catch (Exception)
                    {
                        // its own caller reports it
                    }
                }
                var outcome = result == null ? NewParserOutcome.Fallback : ConvertNewParse(snapshot, result, updateBase, total);
                return await FinishNewPathAsync(snapshot, outcome);
            });
        }

        /// <summary>The colors of a successful new parse, then the code model's lists and side effects: Done or Fallback.</summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        private NewParserOutcome ConvertNewParse(ITextSnapshot snapshot, XSharp.Syntax.Ide.IdeParseResult result, ITextSnapshot updateBase, System.Diagnostics.Stopwatch total)
        {
            var source = snapshot.GetText();
            // The colors of this version, before the conversion (a failure there installs the lexer-only source instead)
            if (ColorsFromParse() && !InstallTreeSource(result, snapshot, source, updateBase))
            {
                NoteNewPathFailure("the tree of version " + snapshot.Version.VersionNumber.ToString() + " has no tokens");
                return NewParserOutcome.Fallback;
            }
            try
            {
                _sourceWalker.ParseDocument(result, source, false);
            }
            catch (Exception e)
            {
                // The half-applied model is not rolled back; the colors switch to the lexer-only source
                NoteNewPathFailure("converting or applying version " + snapshot.Version.VersionNumber.ToString() + " failed: " + e.ToString());
                return NewParserOutcome.Fallback;
            }
            var stats = result.Stats;
            // The lexer counters only with the native lexer on (switched off, the line is today's)
            var lexCounters = XSettings.UseNativeLexer ? " " + XSharp.Syntax.Ide.IdeLexCounters.Summary() : "";
            Logger.Information(FormattableString.Invariant(
                $"XSharpClassifier.ParseAsync new parser v={snapshot.Version.VersionNumber} reparse={stats.ReparseMs:F3} adapter={stats.AdapterMs:F3} convert={_sourceWalker.LastConvertMs:F3} apply={_sourceWalker.LastApplyMs:F3} total={total.Elapsed.TotalMilliseconds:F3} incremental={stats.Incremental} gc={stats.Gen0}/{stats.Gen1}/{stats.Gen2} reused={stats.FragmentsReused} built={stats.FragmentsBuilt} reusefallbacks={stats.ReuseFallbacks} settypes={_sourceWalker.LastSetTypesMs:F3} save={_sourceWalker.LastSaveMs:F3} notify={_sourceWalker.LastNotifyMs:F3} agc={stats.AdapterGen0}/{stats.AdapterGen1}/{stats.AdapterGen2} lazylex={System.Threading.Volatile.Read(ref _lazyLexCount)} oldlex={_seamCounters.OldLex} linelex={_seamCounters.LineLex} udcbuild={_seamCounters.UdcBuild} udcbuildms={_seamCounters.UdcBuildMs:F3} udcfallback={_seamCounters.UdcFallback} udcpending={_seamCounters.UdcPending} bridgelex={TokenSeamCounters.BridgeLex} lexonly={TokenSeamCounters.LexOnly}{lexCounters} buffer={_classifierId} tid={GetCurrentThreadId()} qpc={System.Diagnostics.Stopwatch.GetTimestamp()}"));
            return NewParserOutcome.Done;
        }

        /// <summary>
        /// Installs the TreeTokenSource of a successful new parse of <paramref name="snapshot"/>:
        /// the colors (on demand), the version's line flags (on demand) and its lexer regions (one walk, here on the parse
        /// thread); then repaints the changed lines after an incremental reparse, the whole buffer after a full parse.
        /// False when the result has no token view. A version older than the installed one is not installed.
        /// Its own method: with the option off TreeTokenSource (and so XSharp.Syntax.Ide) is never touched.
        /// </summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        private bool InstallTreeSource(XSharp.Syntax.Ide.IdeParseResult result, ITextSnapshot snapshot, string text, ITextSnapshot updateBase)
        {
            try
            {
                var watch = System.Diagnostics.Stopwatch.StartNew();
                var view = result.Tokens;
                if (view == null)
                    return false;
                // The UDC rules of the document (never built here) mark the UDC keywords of a line lexed alone
                // (format-on-type); a synchronous build there is counted (udcbuild) and logged. They are the rule set the
                // parse decided with, so they are built unless the parse was cached-only and pending or the build failed
                var rules = XSharp.Syntax.Ide.UdcDocumentRules.Of(result);
                int version = snapshot.Version.VersionNumber;
                // Built rules give the colors' UDC keywords from the matcher; not built yet, none (no word list) until the
                // background build below delivers the matcher source of this version (SwapUdcSource)
                var tree = new TreeTokenSource(view, text, version, rules, _seamCounters,
                    info => LogUdcBuild(version, info),
                    e => Logger.Exception(e, "XSharpClassifier: the UDC rules of version " + version.ToString() + " failed; no UDC keywords are marked"));
                var installed = new InstalledSource(tree, snapshot, SourceKind.Tree);
                if (!Install(installed, out var previous))
                {
                    Logger.Information(FormattableString.Invariant($"XSharpClassifier.Colors tree source v={snapshot.Version.VersionNumber} not installed: a newer version is installed"));
                    return true;
                }
                var installMs = watch.Elapsed.TotalMilliseconds;
                AddCost(installed, watch.ElapsedTicks);
                try
                {
                    AfterInstall(installed, previous, result.Stats.Incremental, updateBase, result.Stats.ReparsedStart, result.Stats.ReparsedLength, installMs);
                }
                finally
                {
                    // after AfterInstall: the swap carries over the regions it sets on this version; also when it threw,
                    // so the installed version does not stay pending
                    tree.StartUdcBuild(built => SwapUdcSource(installed, built));
                }
                return true;
            }
            catch (Exception e)
            {
                Logger.Exception(e, "XSharpClassifier.InstallTreeSource");
                return false;
            }
        }

        /// <summary>Logs a synchronous build of the UDC rules of version <paramref name="version"/> (a one-line lex).
        /// Its own method: only the new path names XSharp.Syntax.Ide types.</summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        private static void LogUdcBuild(int version, XSharp.Syntax.Ide.UdcBuildInfo info)
        {
            Logger.Information(FormattableString.Invariant($"XSharpClassifier.Udc build v={version} header={(info.HeaderBuilt ? 1 : 0)} ms={info.Milliseconds:F3} ui={(ThreadHelper.CheckAccess() ? 1 : 0)}"));
        }

        /// <summary>
        /// The matcher source <paramref name="built"/> of the version of <paramref name="pending"/> (a tree source installed
        /// while its UDC rules were being built, TreeTokenSource.StartUdcBuild) replaces it when it is still the installed one
        /// (compare-exchange; not after a newer install or a switch to the lexer-only source). The regions and the color cost carry over;
        /// then the lines painted from the pending source are repainted (consecutive lines joined), never the whole buffer. Runs
        /// on a thread-pool thread: it touches _installed only by compare-exchange and reads the pending lines on the UI thread,
        /// after every GetClassificationSpans that could still paint from the pending source. Its own method: new path only.
        /// </summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        private void SwapUdcSource(InstalledSource pending, TreeTokenSource built)
        {
            try
            {
                int version = pending.Snapshot.Version.VersionNumber;
                if (System.Threading.Volatile.Read(ref pending.Replacement) != null)
                {
                    Logger.Information(FormattableString.Invariant($"XSharpClassifier.Colors udc matcher v={version} not swapped: the version uses the lexer-only source"));
                    return;
                }
                var swapped = new InstalledSource(built, pending.Snapshot, SourceKind.Tree)
                {
                    Regions = System.Threading.Volatile.Read(ref pending.Regions),
                    LazyLexAtInstall = pending.LazyLexAtInstall,
                    LexOnlyLines = System.Threading.Volatile.Read(ref pending.LexOnlyLines),
                };
                if (System.Threading.Interlocked.CompareExchange(ref _installed, swapped, pending) != pending)
                {
                    Logger.Information(FormattableString.Invariant($"XSharpClassifier.Colors udc matcher v={version} not swapped: superseded"));
                    return;
                }
                // a switch of the pending source to the lexer-only source between the check above and the swap stays in force
                var replacement = System.Threading.Volatile.Read(ref pending.Replacement);
                if (replacement != null)
                {
                    System.Threading.Interlocked.CompareExchange(ref swapped.Replacement, replacement, null);
                }
                // From here on the line flags, the identifier index and the cost of this version go to the matcher source
                System.Threading.Volatile.Write(ref pending.Swapped, swapped);
                // the cost charged to the pending source up to the swap (it is never flushed itself: no longer installed); later
                // charges follow Swapped (AddCost); a newer install that flushes swapped before these adds loses them (log accuracy only)
                System.Threading.Interlocked.Add(ref swapped.CostTicks, System.Threading.Interlocked.Read(ref pending.CostTicks));
                System.Threading.Interlocked.Add(ref swapped.CostUiTicks, System.Threading.Interlocked.Read(ref pending.CostUiTicks));
                System.Threading.Interlocked.Add(ref swapped.LazyLexTicks, System.Threading.Interlocked.Read(ref pending.LazyLexTicks));
                var pendingSource = (TreeTokenSource)pending.Source;
                var snapshot = pending.Snapshot;
                // An identifier index built from the pending source (no UDC keywords marked) is dropped and built again from
                // the matcher source on the next request
                var xDocument = GetDocument();
                lock (gate)
                {
                    if (xDocument != null && xDocument.SnapShot == snapshot)
                    {
                        xDocument.SetIdentifierSource(snapshot, () => BuildIdentifierIndex(swapped));
                    }
                }
                Logger.Information(FormattableString.Invariant($"XSharpClassifier.Colors udc matcher v={version} swapped tid={GetCurrentThreadId()}"));
                RaiseClassificationChangedOnUiThread(snapshot, () => PendingSpans(snapshot, pendingSource.PendingLines));
            }
            catch (Exception e)
            {
                Logger.Exception(e, "XSharpClassifier.SwapUdcSource");
            }
        }

        /// <summary>The spans of <paramref name="lines"/> (0 based, ascending) of <paramref name="snapshot"/>, line breaks included,
        /// consecutive lines joined into one span.</summary>
        private static IList<Span> PendingSpans(ITextSnapshot snapshot, IReadOnlyList<int> lines)
        {
            var spans = new List<Span>();
            foreach (var (first, lastLine) in ColorCore.LineRanges(lines))
            {
                if (first < 0 || first >= snapshot.LineCount)
                    continue;
                int last = Math.Min(lastLine, snapshot.LineCount - 1);
                spans.Add(Span.FromBounds(snapshot.GetLineFromLineNumber(first).Start.Position,
                    snapshot.GetLineFromLineNumber(last).EndIncludingLineBreak.Position));
            }
            return spans;
        }

        /// <summary>
        /// The paint of <paramref name="firstLine"/>..<paramref name="lastLine"/> of a tree source, noted
        /// before its colors are read (TreeTokenSource.NotePainted: the lines a pending source repaints after the swap). Its own
        /// method: only the new path names TreeTokenSource.
        /// </summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        private static void NotePainted(InstalledSource installed, int firstLine, int lastLine)
        {
            if (installed.Effective == installed && installed.Source is TreeTokenSource tree)
                tree.NotePainted(firstLine, lastLine);
        }

        /// <summary>Publishes <paramref name="installed"/> unless a newer version of the buffer is installed already.</summary>
        private bool Install(InstalledSource installed, out InstalledSource previous)
        {
            while (true)
            {
                previous = System.Threading.Volatile.Read(ref _installed);
                if (previous != null && previous.Snapshot.TextBuffer == installed.Snapshot.TextBuffer &&
                    previous.Snapshot.Version.VersionNumber > installed.Snapshot.Version.VersionNumber)
                {
                    return false;
                }
                var lazyLexes = System.Threading.Volatile.Read(ref _lazyLexCount);
                installed.LazyLexAtInstall = lazyLexes;
                if (System.Threading.Interlocked.CompareExchange(ref _installed, installed, previous) == previous)
                {
                    // From now on the installed source serves every version
                    _beforeInstall.Clear();
                    AbsorbPendingLazy(installed);
                    if (previous != null)
                    {
                        // the version is superseded: its color cost is complete (calls on it after this are charged to the new one)
                        FlushColorCost(previous, lazyLexes);
                    }
                    return true;
                }
            }
        }

        /// <summary>
        /// Adds <paramref name="ticks"/> (Stopwatch ticks) to the color cost of <paramref name="installed"/>, and
        /// to its UI share when called on the UI thread. No allocation; GetClassificationSpans calls it on every paint.
        /// </summary>
        private static void AddCost(InstalledSource installed, long ticks)
        {
            // A charge to a swapped pending source goes to its replacement, which is the one flushed
            installed = installed.Latest;
            System.Threading.Interlocked.Add(ref installed.CostTicks, ticks);
            if (ThreadHelper.CheckAccess())
            {
                System.Threading.Interlocked.Add(ref installed.CostUiTicks, ticks);
            }
        }

        /// <summary>
        /// The time of a lazy whole-file lex of <paramref name="snapshot"/> is color cost of that
        /// version (colors, the UI share when it ran on the UI thread) and is reported separately as lazylexms. Rule: the
        /// installed version if it is that snapshot; a version not installed yet (the install comes later, e.g. a consumer asked
        /// for tokens before its parse finished) is kept in _pendingLazy and added by Install; a version already superseded is
        /// charged to the installed (newer) one, as the late GetClassificationSpans calls are.
        /// </summary>
        private void ChargeLazyLex(ITextSnapshot snapshot, long ticks)
        {
            bool ui = ThreadHelper.CheckAccess();
            lock (_pendingLazy)
            {
                var installed = System.Threading.Volatile.Read(ref _installed);
                if (installed == null || (installed.Snapshot != snapshot &&
                    installed.Snapshot.TextBuffer == snapshot.TextBuffer &&
                    installed.Snapshot.Version.VersionNumber < snapshot.Version.VersionNumber))
                {
                    // not installed yet: Install takes it (under this lock, so a later install cannot miss it)
                    var version = snapshot.Version.VersionNumber;
                    if (!_pendingLazy.TryGetValue(version, out var entry))
                    {
                        entry = new long[2];
                        _pendingLazy[version] = entry;
                    }
                    entry[0] += ticks;
                    if (ui)
                    {
                        entry[1] += ticks;
                    }
                    return;
                }
                System.Threading.Interlocked.Add(ref installed.CostTicks, ticks);
                System.Threading.Interlocked.Add(ref installed.LazyLexTicks, ticks);
                if (ui)
                {
                    System.Threading.Interlocked.Add(ref installed.CostUiTicks, ticks);
                }
            }
        }

        /// <summary>The lazy lex time of the version of <paramref name="installed"/> that came before its install (see ChargeLazyLex).</summary>
        private void AbsorbPendingLazy(InstalledSource installed)
        {
            lock (_pendingLazy)
            {
                if (_pendingLazy.Count == 0)
                    return;
                var version = installed.Snapshot.Version.VersionNumber;
                if (_pendingLazy.TryGetValue(version, out var entry))
                {
                    System.Threading.Interlocked.Add(ref installed.CostTicks, entry[0]);
                    System.Threading.Interlocked.Add(ref installed.LazyLexTicks, entry[0]);
                    System.Threading.Interlocked.Add(ref installed.CostUiTicks, entry[1]);
                }
                foreach (var key in _pendingLazy.Keys.Where(k => k <= version).ToList())
                {
                    _pendingLazy.Remove(key);
                }
            }
        }

        /// <summary>
        /// Logs the color cost of a superseded version once, as its own line (the parts come after the version's
        /// new-parser line): "XSharpClassifier.Colors cost v=N colors=ms colorsui=ms lazylex=n" (--analyze-vs-log). lazylex = the
        /// lazy whole-file lexes of XDocument between this version's install and the next one's (<paramref name="lazyLexesNow"/>).
        /// </summary>
        private void FlushColorCost(InstalledSource installed, int lazyLexesNow)
        {
            if (System.Threading.Interlocked.Exchange(ref installed.CostFlushed, 1) != 0)
                return;
            double toMs = 1000.0 / System.Diagnostics.Stopwatch.Frequency;
            double colors = System.Threading.Interlocked.Read(ref installed.CostTicks) * toMs;
            double ui = System.Threading.Interlocked.Read(ref installed.CostUiTicks) * toMs;
            Logger.Information(FormattableString.Invariant($"XSharpClassifier.Colors cost v={installed.Snapshot.Version.VersionNumber} colors={colors:F3} colorsui={ui:F3} lazylex={lazyLexesNow - installed.LazyLexAtInstall} lazylexms={System.Threading.Interlocked.Read(ref installed.LazyLexTicks) * toMs:F3}"));
        }

        /// <summary>
        /// After a source was installed: the line flags of its version from the source, its lexer regions, the color dump
        /// and the repaint (the changed lines after an incremental reparse, else the whole buffer).
        /// </summary>
        private void AfterInstall(InstalledSource installed, InstalledSource previous, bool incremental, ITextSnapshot updateBase, int reparsedStart, int reparsedLength, double installMs)
        {
            var snapshot = installed.Snapshot;
            var regionWatch = System.Diagnostics.Stopwatch.StartNew();
            var xDocument = GetDocument();
            XSharpLineState lineState = null;
            lock (gate)
            {
                if (xDocument != null && xDocument.SnapShot == snapshot)
                {
                    // The version's line flags and its identifier index on demand from its source
                    lineState = xDocument.LineState;
                    // From the matcher source once it replaced a pending one (SwapUdcSource)
                    lineState.SetProvider((int line, out bool final) =>
                    {
                        final = true;
                        return SourceFlags(installed.Latest, line);
                    });
                    xDocument.SetIdentifierSource(snapshot, () => BuildIdentifierIndex(installed.Latest));
                }
            }
            var effectivePrevious = previous?.Effective;
            // Only when the update started from the installed version; otherwise the re-parsed ranges of the updates
            // in between (installs refused or superseded) are unknown and the whole buffer is repainted
            bool followsPrevious = incremental && reparsedStart >= 0 && installed.Kind == SourceKind.Tree && effectivePrevious != null && effectivePrevious.Kind == SourceKind.Tree
                && updateBase != null && updateBase == effectivePrevious.Snapshot;
            var regionSet = Regions(installed, followsPrevious ? effectivePrevious : null, reparsedStart, reparsedLength);
            var regionTags = new List<ClassificationSpan>();
            foreach (var region in regionSet.Regions)
            {
                regionTags.Add(new TextSpan(region.Start, region.Length).ToClassificationSpan(snapshot, region.IsStart ? xsharpRegionStart : xsharpRegionStop));
            }
            lock (gate)
            {
                if (System.Threading.Volatile.Read(ref _installed) == installed)
                {
                    _lexerRegions = regionTags;
                }
            }
            var regionMs = regionWatch.Elapsed.TotalMilliseconds;
            AddCost(installed, regionWatch.ElapsedTicks);
            DumpSourceColors(installed, lineState, regionTags);
            IList<Span> changed = null;
            if (followsPrevious)
            {
                // The changed lines plus the re-parsed range (an edit can recolor lines it does not touch,
                // e.g. a /* whose */ is further down in the same entity)
                changed = ChangedLines(effectivePrevious.Snapshot, snapshot);
                if (changed != null && reparsedLength > 0)
                {
                    var spans = new List<Span>(changed);
                    int start = Math.Min(reparsedStart, snapshot.Length);
                    int end = Math.Min(reparsedStart + reparsedLength, snapshot.Length);
                    var first = snapshot.GetLineFromPosition(start);
                    var last = end > start ? snapshot.GetLineFromPosition(end) : first;
                    spans.Add(Span.FromBounds(first.Start.Position, last.EndIncludingLineBreak.Position));
                    changed = new NormalizedSpanCollection(spans);
                }
            }
            Logger.Information(FormattableString.Invariant($"XSharpClassifier.Colors source={NewPathSources.NameOf(installed.Kind)} v={snapshot.Version.VersionNumber} install={installMs:F3} regions={regionMs:F3} regionsinc={(regionSet.Incremental ? 1 : 0)} regioncheck={System.Threading.Volatile.Read(ref _regionChecks)}/{System.Threading.Volatile.Read(ref _regionMismatches)} incremental={incremental} base={(updateBase == null ? -1 : updateBase.Version.VersionNumber)} previous={(effectivePrevious == null ? -1 : effectivePrevious.Snapshot.Version.VersionNumber)} reparsed={reparsedStart}+{reparsedLength} repaint={(changed == null ? "all" : changed.Count.ToString(System.Globalization.CultureInfo.InvariantCulture) + " spans/" + changed.Sum(s => s.Length).ToString(System.Globalization.CultureInfo.InvariantCulture) + " chars lines " + string.Join(",", changed.Select(s => (snapshot.GetLineNumberFromPosition(s.Start) + 1).ToString(System.Globalization.CultureInfo.InvariantCulture) + "-" + (snapshot.GetLineNumberFromPosition(Math.Max(s.Start, s.End - 1)) + 1).ToString(System.Globalization.CultureInfo.InvariantCulture))))} tid={GetCurrentThreadId()}"));
            RaiseClassificationChanged(snapshot, changed);
        }

        /// <summary>
        /// The lexer regions of the version of <paramref name="installed"/>. After an incremental reparse that started from
        /// <paramref name="previous"/> (else null) they are derived from the previous version's regions over a window
        /// of the edits and the re-parsed range (ColorCore.LexerRegionsAfterEdit); otherwise, and whenever that is not exact, one
        /// walk over the whole file. Kept on <paramref name="installed"/> when they come from its tree source.
        /// </summary>
        private LexerRegionSet Regions(InstalledSource installed, InstalledSource previous, int reparsedStart, int reparsedLength)
        {
            bool isFoxPro = IsFoxPro;
            bool disableRegions = XEditorSettings.DisableRegions;
            LexerRegionSet regions = null;
            var previousRegions = previous == null ? null : System.Threading.Volatile.Read(ref previous.Regions);
            if (previousRegions != null && installed.Effective == installed
                && ChangedRange(previous.Snapshot, installed.Snapshot, out int changeStart, out int changeEnd))
            {
                var snapshot = installed.Snapshot;
                int windowStart = Math.Min(changeStart, Math.Min(reparsedStart, snapshot.Length));
                int windowEnd = Math.Max(changeEnd, Math.Min(reparsedStart + reparsedLength, snapshot.Length));
                try
                {
                    regions = ColorCore.LexerRegionsAfterEdit(previous.Source, previousRegions, installed.Source, windowStart, windowEnd,
                        snapshot.Length - previous.Snapshot.Length, isFoxPro, disableRegions);
                }
                catch (Exception e)
                {
                    // a tree source exception: the walk below meets it again and switches the version to the lexer-only source
                    Logger.Exception(e, "XSharpClassifier.Regions (incremental)");
                    regions = null;
                }
                if (regions != null && System.Threading.Interlocked.Increment(ref _regionDerivations) % RegionCheckInterval == 0)
                {
                    // The self-check, the whole-file walk the region chain proof compares with (ColorSeam.CheckRegionChain);
                    // on a difference the whole-file regions are kept (and the next versions chain from them)
                    var derived = regions;
                    var full = UseSource(installed, s => ColorCore.LexerRegionSetOf(s, isFoxPro, disableRegions));
                    System.Threading.Interlocked.Increment(ref _regionChecks);
                    if (!full.Regions.SequenceEqual(derived.Regions))
                    {
                        System.Threading.Interlocked.Increment(ref _regionMismatches);
                        Logger.Information(FormattableString.Invariant($"XSharpClassifier.Regions selfcheck mismatch v={snapshot.Version.VersionNumber}"));
                        regions = full;
                    }
                }
            }
            if (regions == null)
            {
                regions = UseSource(installed, s => ColorCore.LexerRegionSetOf(s, isFoxPro, disableRegions));
            }
            if (installed.Kind == SourceKind.Tree && installed.Effective == installed)
            {
                System.Threading.Volatile.Write(ref installed.Regions, regions);
            }
            return regions;
        }

        /// <summary>
        /// The text changes from <paramref name="from"/> to <paramref name="to"/> as one range of <paramref name="to"/>, from the
        /// first changed character to behind the last one: the text in front of <paramref name="start"/> is the same in both,
        /// the text from <paramref name="end"/> on is the text of <paramref name="from"/> from end - (length delta) on. False
        /// when the versions cannot be followed.
        /// </summary>
        private static bool ChangedRange(ITextSnapshot from, ITextSnapshot to, out int start, out int end)
        {
            start = int.MaxValue;
            end = -1;
            if (from.TextBuffer != to.TextBuffer || from.Version.VersionNumber > to.Version.VersionNumber)
                return false;
            for (var version = from.Version; version.VersionNumber < to.Version.VersionNumber; version = version.Next)
            {
                if (version.Next == null || version.Changes == null)
                    return false;
                foreach (var change in version.Changes)
                {
                    var span = version.Next.CreateTrackingSpan(change.NewSpan, SpanTrackingMode.EdgeInclusive).GetSpan(to.Version);
                    start = Math.Min(start, span.Start);
                    end = Math.Max(end, span.End);
                }
            }
            if (end < 0)
            {
                // no change: an empty window
                start = 0;
                end = 0;
            }
            return true;
        }

        /// <summary>
        /// The text changes from <paramref name="from"/> to <paramref name="to"/> as spans of <paramref name="to"/> extended to
        /// whole lines (line breaks included), or null (repaint all) when the versions cannot be followed.
        /// </summary>
        private static IList<Span> ChangedLines(ITextSnapshot from, ITextSnapshot to)
        {
            if (from.TextBuffer != to.TextBuffer || from.Version.VersionNumber > to.Version.VersionNumber)
                return null;
            var spans = new List<Span>();
            for (var version = from.Version; version.VersionNumber < to.Version.VersionNumber; version = version.Next)
            {
                if (version.Next == null || version.Changes == null)
                    return null;
                foreach (var change in version.Changes)
                {
                    var span = version.Next.CreateTrackingSpan(change.NewSpan, SpanTrackingMode.EdgeInclusive).GetSpan(to.Version);
                    var first = to.GetLineFromPosition(span.Start);
                    var last = span.End > span.Start ? to.GetLineFromPosition(span.End) : first;
                    spans.Add(Span.FromBounds(first.Start.Position, last.EndIncludingLineBreak.Position));
                }
            }
            return new NormalizedSpanCollection(spans);
        }

        /// <summary>
        /// Raises ClassificationChanged on the UI thread: for <paramref name="spans"/> of <paramref name="snapshot"/>, or for the
        /// whole snapshot when it is null.
        /// </summary>
        private void RaiseClassificationChanged(ITextSnapshot snapshot, IList<Span> spans)
        {
            if (spans != null && spans.Count == 0)
                return;
            RaiseClassificationChangedOnUiThread(snapshot, () => spans);
        }

        /// <summary>
        /// <see cref="RaiseClassificationChanged(ITextSnapshot, IList{Span})"/> with the spans computed on the UI thread, right
        /// before the event (null: the whole snapshot; empty: no event).
        /// </summary>
        private void RaiseClassificationChangedOnUiThread(ITextSnapshot snapshot, Func<IList<Span>> spansOnUiThread)
        {
            if (_first || ClassificationChanged == null)
                return;
            // deliberately fire-and-forget (the parse thread must not wait for the UI thread), as DropDownClient does
#pragma warning disable VSSDK007
            ThreadHelper.JoinableTaskFactory.RunAsync(async delegate
            {
                await ThreadHelper.JoinableTaskFactory.SwitchToMainThreadAsync();
                var handler = ClassificationChanged;
                if (handler == null)
                    return;
                var spans = spansOnUiThread();
                if (spans != null && spans.Count == 0)
                    return;
                if (spans == null)
                {
                    handler(this, new ClassificationChangedEventArgs(new SnapshotSpan(snapshot, 0, snapshot.Length)));
                }
                else
                {
                    foreach (var span in spans)
                    {
                        handler(this, new ClassificationChangedEventArgs(new SnapshotSpan(snapshot, span)));
                    }
                }
            }).FileAndForget("xsharp/classifier/classificationchanged");
#pragma warning restore VSSDK007
        }

        /// <summary>
        /// Runs <paramref name="work"/> on the effective source of <paramref name="installed"/>. An exception of a tree source
        /// (a bug) is logged once and switches that version to its lexer-only source (SwitchToLexOnly: the new lexer, never
        /// the old one), on which the work runs again. An exception of a lexer-only source reaches the caller.
        /// </summary>
        private T UseSource<T>(InstalledSource installed, Func<IXsTokenSource, T> work)
        {
            var effective = installed.Effective;
            if (effective.Kind != SourceKind.Tree)
                return work(effective.Source);
            try
            {
                return work(effective.Source);
            }
            catch (Exception e)
            {
                if (System.Threading.Interlocked.Exchange(ref _treeExceptionLogged, 1) == 0)
                {
                    Logger.Exception(e, "XSharpClassifier: the tree token source failed; version " + installed.Snapshot.Version.VersionNumber.ToString() + " switches to the lexer-only source");
                }
                return work(SwitchToLexOnly(installed).Source);
            }
        }

        /// <summary>
        /// The lexer-only source of the version of <paramref name="installed"/> (one lex of the new lexer, set
        /// once, counted as lexonly) after its tree source threw; whole-buffer repaint.
        /// </summary>
        private InstalledSource SwitchToLexOnly(InstalledSource installed)
        {
            var replacement = System.Threading.Volatile.Read(ref installed.Replacement);
            if (replacement != null)
                return replacement;
            var snapshot = installed.Snapshot;
            replacement = new InstalledSource(LexOnlyVersion(snapshot.GetText(), snapshot.Version.VersionNumber), snapshot, SourceKind.LexOnly);
            System.Threading.Interlocked.CompareExchange(ref installed.Replacement, replacement, null);
            Logger.Information(FormattableString.Invariant($"XSharpClassifier.Colors source=lexonly v={snapshot.Version.VersionNumber} after an exception of the tree source"));
            RaiseClassificationChanged(snapshot, null);
            return installed.Effective;
        }

        /// <summary>
        /// No old-lexer fallback: the lexer-only source of <paramref name="text"/> (version <paramref name="version"/>)
        /// with the options of the new parse (SourceWalker.NewDocument: the active parse options, the walker's path), counted as
        /// lexonly. Its own method: new path only (NewPathSources names TreeTokenSource behind NoInlining).
        /// </summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        private IXsTokenSource LexOnlyVersion(string text, int version)
        {
            NewParseOptions(out var path, out var dialect, out var values);
            return NewPathSources.LexOnlyVersion(text, path, dialect, values, version, _seamCounters, LexOnlyLog(version));
        }

        /// <summary><see cref="LexOnlyVersion"/> for its one-line lex only (NewPathSources.LazyLineLexer): not counted.</summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        private IXsTokenSource LexOnlyLines(string text, int version)
        {
            NewParseOptions(out var path, out var dialect, out var values);
            return NewPathSources.LexOnlyLines(text, path, dialect, values, version, _seamCounters, LexOnlyLog(version));
        }

        private static Action<Exception> LexOnlyLog(int version)
            => e => Logger.Exception(e, "XSharpClassifier: the UDC rules of the lexer-only source of version " + version.ToString() + " failed; no UDC keywords are marked");

        /// <summary>The path, dialect and option values the new parse of this buffer uses (SourceWalker.NewDocument).</summary>
        private void NewParseOptions(out string path, out string dialect, out IReadOnlyList<string> values)
        {
            var options = _sourceWalker?.ActiveParseOptions;
            path = _sourceWalker?.SourcePath ?? _file?.FullPath;
            dialect = options?.Dialect.ToString() ?? XDialect.Core.ToString();
            values = options?.VsValues == null ? Array.Empty<string>() : options.VsValues.ToArray();
        }

        /// <summary>
        /// The token source of <paramref name="snapshot"/> for the consumers, never null; read it per call.
        /// New path (a source is installed): the installed (effective) source, shifted to <paramref name="snapshot"/> line by line,
        /// a changed line lexed alone with that source's one-line lex (the new lexer) and counted. New path before the first
        /// install (document open): the lexer-only source of <paramref name="snapshot"/> (built and counted as lexonly once
        /// per version), never the old lexer; the same in brake mode (with colorization off only when a document
        /// exists, without one the empty source). Old path: the document's LexerTokenSource of its version
        /// (XDocument.OldPathTokenSource), nothing counted. The choice: NewPathSources.ConsumerSourceOf. Reads _installed only
        /// (Volatile.Read), never waits on _ideGate, and names no XSharp.Syntax.Ide type.
        /// </summary>
        /// <summary>
        /// The whole-file token list of the tree installed for exactly <paramref name="snapshot"/> (TokenBridge.WholeFileTokensOf:
        /// no parse, no lex, nothing counted); null on the old path, before the first install, for another version and for a
        /// source that is not a tree source. A consumer that needs the whole list on the new path (the inlay hints) takes it here
        /// instead of XDocument.Tokens, which would lex the lazy version again.
        /// </summary>
        internal IList<IToken> InstalledWholeFileTokens(ITextSnapshot snapshot)
        {
            var installed = System.Threading.Volatile.Read(ref _installed);
            if (installed == null || snapshot == null)
                return null;
            var effective = installed.Effective;
            return effective.Snapshot == snapshot ? TokenBridge.WholeFileTokensOf(effective.Source) : null;
        }

        internal IXsTokenSource GetTokenSource(ITextSnapshot snapshot)
        {
            if (snapshot == null)
                snapshot = _buffer.CurrentSnapshot;
            var installed = System.Threading.Volatile.Read(ref _installed);
            if (installed != null && installed.Snapshot.TextBuffer == snapshot.TextBuffer)
                return SeamSource(installed.Effective, snapshot);
            // In brake mode the before-install lexer-only source too (colorization off: only with a document), never
            // the old path's source
            var step = NewPathSources.LexStepOf(Mode(), XEditorSettings.DisableSyntaxHighlighting);
            // the tree path and the brake install do not ask for the document (as before)
            var xDocument = step == LexStep.TreeParse || step == LexStep.BrakeInstall ? null : GetDocument();
            switch (NewPathSources.ConsumerSourceOf(step, false, xDocument != null))
            {
                case ConsumerSource.BeforeInstall:
                    return BeforeInstallSource(snapshot);
                case ConsumerSource.OldPath:
                    return xDocument.OldPathTokenSource(snapshot);
                default:
                    // no document yet: an empty base, every line lexed alone into nothing
                    return NewPathSources.EmptySource(new SnapshotLines(snapshot, null, false));
            }
        }

        /// <summary>
        /// The broken directive lines of the installed tree (<see cref="DirectiveErrorTags.For"/>) and the
        /// snapshot their positions belong to, for the editor's error tags; empty (null snapshot) on the old path, in brake mode and
        /// before the first install. No parse: the tags come from the tree the colors are read from. Reads _installed only
        /// (Volatile.Read, no wait on _ideGate); XSharp.Syntax.Ide is touched only when a source is installed (the new path).
        /// </summary>
        internal IReadOnlyList<(int Start, int Length, string Message)> GetDirectiveTags(out ITextSnapshot snapshot)
        {
            snapshot = null;
            var installed = System.Threading.Volatile.Read(ref _installed);
            if (installed == null)
                return Array.Empty<(int Start, int Length, string Message)>();
            var effective = installed.Effective;
            if (effective.Kind != SourceKind.Tree)
                return Array.Empty<(int Start, int Length, string Message)>();
            snapshot = effective.Snapshot;
            return DirectiveErrorTags.For(effective.Source);
        }

        /// <summary>The lexer-only source of <paramref name="snapshot"/> before the buffer's first install.</summary>
        private IXsTokenSource BeforeInstallSource(ITextSnapshot snapshot)
        {
            int version = snapshot.Version.VersionNumber;
            NewParseOptions(out var path, out var dialect, out var values);
            return NewPathSources.BeforeInstall(_beforeInstall, snapshot.TextBuffer, new SnapshotLines(snapshot, snapshot, false),
                snapshot.GetText, path, dialect, values, _seamCounters,
                e => Logger.Exception(e, "XSharpClassifier.GetTokenSource: the lexer-only source of version " + version.ToString() + " failed"));
        }

        /// <summary>
        /// The new path's source of <paramref name="snapshot"/> over the effective installed source: a changed line lexed
        /// alone with the source's one-line lex, after an exception of the source with the new lexer's one-line lex of the version
        /// (its lexer-only source, built on the first call and kept on <paramref name="effective"/>); both counted as linelex.
        /// </summary>
        private IXsTokenSource SeamSource(InstalledSource effective, ITextSnapshot snapshot)
        {
            IXsTokenSource source = effective.Source;
            var xDocument = GetDocument();
            var version = effective.Snapshot.Version.VersionNumber;
            // a lexer-only source's own one-line lex is the new lexer's already
            LineLexer fallback = effective.Kind == SourceKind.Tree ? LexOnlyLinesOf(effective) : null;
            return NewPathSources.Seam(source, new SnapshotLines(snapshot, effective.Snapshot, true), fallback,
                line => xDocument != null && xDocument.HasLineState(line, LineFlags.IsContinued), _seamCounters,
                e => Logger.Exception(e, "XSharpClassifier.GetTokenSource: the token source of version " + version.ToString() + " failed; the line is lexed alone"));
        }

        /// <summary>The new lexer's one-line lex of the version of <paramref name="installed"/>, created once (lazy: its
        /// lexer-only source is built on the first line lexed with it).</summary>
        private LineLexer LexOnlyLinesOf(InstalledSource installed)
        {
            var lexer = System.Threading.Volatile.Read(ref installed.LexOnlyLines);
            if (lexer != null)
                return lexer;
            var snapshot = installed.Snapshot;
            System.Threading.Interlocked.CompareExchange(ref installed.LexOnlyLines,
                NewPathSources.LazyLineLexer(() => LexOnlyLines(snapshot.GetText(), snapshot.Version.VersionNumber)), null);
            return System.Threading.Volatile.Read(ref installed.LexOnlyLines);
        }

        /// <summary>The lexical line flags of <paramref name="line"/> from an installed source (XSharpLineState provider).</summary>
        private LineFlags SourceFlags(InstalledSource installed, int line)
        {
            var start = System.Diagnostics.Stopwatch.GetTimestamp();
            try
            {
                return UseSource(installed, s => ColorCore.FlagsOf(s, line));
            }
            catch (Exception e)
            {
                Logger.Exception(e, "XSharpClassifier.SourceFlags");
                return LineFlags.None;
            }
            finally
            {
                // A lazy line-state build is a color cost of the version
                AddCost(installed, System.Diagnostics.Stopwatch.GetTimestamp() - start);
            }
        }

        /// <summary>
        /// The identifier index of an installed version (XDocument.Identifiers of a lazy version), from
        /// ColorCore.Identifiers, on the first request. The key is the identifier's text: on a tree source the source text,
        /// on the old path IToken.Text; both hold the whole token including a leading "@@" (the lexer keeps it in the text).
        /// </summary>
        private IDictionary<string, IList<IToken>> BuildIdentifierIndex(InstalledSource installed)
        {
            var ids = new Dictionary<string, IList<IToken>>(StringComparer.OrdinalIgnoreCase);
            try
            {
                var watch = System.Diagnostics.Stopwatch.StartNew();
                var found = UseSource(installed, s => ColorCore.Identifiers(s).Select(id => (id.Name, id.Start, Line: s.LineOf(id.Start))).ToList());
                foreach (var id in found)
                {
                    var token = new CommonToken(XSharpLexer.ID, id.Name)
                    {
                        StartIndex = id.Start,
                        StopIndex = id.Start + id.Name.Length - 1,
                        Line = id.Line + 1,
                    };
                    if (!ids.TryGetValue(id.Name, out var list))
                    {
                        list = new List<IToken>();
                        ids.Add(id.Name, list);
                    }
                    list.Add(token);
                }
                Logger.Information(FormattableString.Invariant($"XSharpClassifier.Colors identifiers v={installed.Snapshot.Version.VersionNumber} ms={watch.Elapsed.TotalMilliseconds:F3} count={found.Count} names={ids.Count} tid={GetCurrentThreadId()}"));
                AddCost(installed, watch.ElapsedTicks);
            }
            catch (Exception e)
            {
                Logger.Exception(e, "XSharpClassifier.BuildIdentifierIndex");
            }
            return ids;
        }
#endregion

        private void RegisterEntityBoundaries()
        {
            // Register the entity boundaries for the line separators
            // The LineState array already has info about inactive lines
            // and comment lines
            XDocument xDocument = GetDocument();
            if (xDocument == null)
                return;
            xDocument.SetEntities(_sourceWalker.EntityList);
            foreach (var entity in _sourceWalker.EntityList)
            {
                // Include the leading XML comments for the Dividers
                var line = entity.Range.StartLine;
                if (entity.StartOfXmlComments >= 0 && !string.IsNullOrEmpty(entity.XmlComments))
                    line = entity.StartOfXmlComments;
                if (entity.SingleLine)
                {
                    _lineState.SetFlags(line, LineFlags.SingleLineEntity);
                }
                else
                {
                    _lineState.SetFlags(line, LineFlags.EntityStart);
                }
            }
            LineStateChanged?.Invoke(this, new EventArgs());
        }
        private void DoRepaintRegions()
        {
            if (_buffer.Properties.ContainsProperty(typeof(XSharpOutliningTagger)))
            {
                var tagger = _buffer.Properties[typeof(XSharpOutliningTagger)] as XSharpOutliningTagger;
                tagger.Update();
            }

        }

        private IList<ClassificationSpan> BuildRegionTags(IList<XSourceEntity> entities, IList<XSourceBlock> blocks, ITextSnapshot snapshot, IClassificationType _, IClassificationType _1)
        {
            if (XEditorSettings.DisableRegions)
            {
                return new List<ClassificationSpan>();
            }
            Logger.Information("-->> XSharpClassifier.BuildRegionTags()");
            var regions = new List<ClassificationSpan>();
            foreach (var entity in entities)
            {
                if (entity is XSourceMemberSymbol member)
                {
                    if (member.SingleLine)
                    {
                        continue;
                    }
                }
                var startPos = entity.Interval.Start;
                var endPos = entity.Interval.Stop;
                AddRegionSpan(regions, snapshot, startPos, endPos);
            }
            _document.SetBlocks(blocks);

            foreach (var block in blocks)
            {
                var startPos = block.Token.StartIndex;
                var endPos = block.Last.Token.StopIndex;

                AddRegionSpan(regions, snapshot, startPos, endPos);
                if (block.Children.Count > 1)
                {
                    var lastline = block.Token.Line;
                    var canJump = block.CanJump;
                    foreach (var child in block.Children)
                    {
                        // Jump statements are also children of the block
                        // but should not result in a region
                        // HACK
                        // the two JUMP keywords are hard coded for simplicity
                        bool addRegion = true;
                        if (canJump)
                        {
                            addRegion = child.Token.Type != XSharpLexer.EXIT && child.Token.Type != XSharpLexer.LOOP;
                        }
                        if (addRegion)
                        {
                            if (child.Token.Line > lastline + 1 && child.Token.Line >= 2)
                            {
                                // the child is a line with CASE, ELSE, ELSEIF CATCH etc.
                                // we want the last token of the previous like to be the end of the previous block
                                endPos = snapshot.GetLineFromLineNumber(child.Token.Line - 2).End;
                                AddRegionSpan(regions, snapshot, startPos, endPos);
                            }
                            startPos = child.Token.StartIndex;
                            lastline = child.Token.Line;
                        }
                    }
                }
            }
            Logger.Information("<<-- XSharpClassifier.BuildRegionTags()");
            return regions;
        }
        private void AddRegionSpan(List<ClassificationSpan> regions, ITextSnapshot snapshot, int startPos, int endPos)
        {
            try
            {
                TextSpan tokenSpan;
                ClassificationSpan span;
                if (endPos > snapshot.Length)
                {
                    endPos = snapshot.Length;
                }
                if (startPos < snapshot.Length)
                {
                    var line = snapshot.GetLineFromPosition(startPos);
                    int nLineLength = line.Length;
                    tokenSpan = new TextSpan(startPos, nLineLength);
                    span = tokenSpan.ToClassificationSpan(snapshot, xsharpRegionStart);
                    regions.Add(span);
                    line = snapshot.GetLineFromPosition(endPos);
                    endPos = line.Start;
                    nLineLength = line.Length;
                    tokenSpan = new TextSpan(endPos, nLineLength);
                    span = tokenSpan.ToClassificationSpan(snapshot, xsharpRegionStop);
                    regions.Add(span);
                }
            }
            catch (Exception e)
            {
                System.Diagnostics.Debug.WriteLine("Error setting region: " + e.Message);
            }
            return;
        }

        /// <summary>The one mapping from the colorizer core's color kinds to the classification types.</summary>
        private static IClassificationType ClassificationTypeOf(XsColorKind kind)
        {
            switch (kind)
            {
                case XsColorKind.Keyword:
                    return xsharpKeywordType;
                case XsColorKind.Identifier:
                    return xsharpIdentifierType;
                case XsColorKind.Comment:
                    return xsharpCommentType;
                case XsColorKind.String:
                    return xsharpStringType;
                case XsColorKind.Number:
                    return xsharpNumberType;
                case XsColorKind.Literal:
                    return xsharpLiteralType;
                case XsColorKind.Operator:
                    return xsharpOperatorType;
                case XsColorKind.Preprocessor:
                    return xsharpPPType;
                case XsColorKind.Excluded:
                    return xsharpInactiveType;
                case XsColorKind.TextBlock:
                    return xsharpTextType;
                default:
                    return null;
            }
        }

        private void addKw(XKeyword kw, int iLine)
        {

            if (kw.IsEmpty)
                return;
            var isContinued = _document.HasLineState(iLine, LineFlags.IsContinued);

            if ( isContinued)
            {
                var afterAttribute = _document.HasLineState(iLine-1, LineFlags.StartsWithAttribute);
                if ( ! afterAttribute)
                {
                    // prevent IF( at the start of a continued line to be recognized as a block
                    return;
                }
            }
            var isStart = kw.IsStart();
            var isEnd = kw.IsStop();
            var isMiddle = kw.IsMiddle();
            if (isStart)
            {
                var rule = XFormattingRule.GetFirstRuleByStart(kw);
                RuleStack.Push(rule);
            }

            if (isEnd || isMiddle || isStart)
            {
                _lineKeywords.Set(iLine, kw);
                if (kw.IsSingle && kw.IsEnd && CurrentRule != null)
                {
                    if (CurrentRule.Flags.HasFlag(XFormattingFlags.End))
                        isEnd = true;
                }
            }
            if (isEnd)
            {
                if (RuleStack.Count > 0)
                    RuleStack.Pop();
            }
        }
        private XFormattingRule CurrentRule => RuleStack?.Count == 0 ? null : RuleStack.Peek();
        private Stack<XFormattingRule> RuleStack;
        private void BuildColorClassifications()
        {
            if (_document == null)
                return;
            var snapshot = _document.SnapShot;
            if (_buffer.CurrentSnapshot != snapshot)
                return;
            var tokens = _document.Tokens;
            Debug("Start building Classifications at {0}, version {1}", DateTime.Now, snapshot.Version.ToString());
            XClassificationSpans newtags;
            var lineTokens = new Dictionary<int, IList<IToken>>(snapshot.LineCount);
            var currentLine = new List<IToken>();
            var ids = new ConcurrentDictionary<string, IList<IToken>>(StringComparer.OrdinalIgnoreCase);
            RuleStack = new Stack<XFormattingRule>();
            var regionTags = new List<ClassificationSpan>();
            if (tokens != null)
            {
                // Colors, lexical line flags, lexer regions and identifiers come from the colorizer core, in one
                // pass over the pieces (ColorCore.ClassifyAll)
                // the one-line lex of the token seam: a changed line of a newer snapshot
                var source = new LexerTokenSource(tokens, GetLexedText(snapshot), snapshot.Version.VersionNumber, _document.LexLineAlone);
                bool withIdentifiers = XEditorSettings.IdentifierCase || !XEditorSettings.DisableHighLightWord;
                var result = System.Threading.Interlocked.Exchange(ref _colorResult, null) ?? new ColorResult();
                ColorCore.ClassifyAll(source, IsFoxPro, XEditorSettings.DisableRegions, withIdentifiers, result);
                // line flags first: the line keywords below read IsContinued and StartsWithAttribute.
                // LineCount itself too: a line continuation or TEXT block on the last line flags the line after it.
                var lineFlags = result.Flags;
                for (int line = 0; line < result.FlagCount; line++)
                {
                    var flags = lineFlags[line];
                    if (flags == LineFlags.None)
                        continue;
                    if ((flags & LineFlags.StartsWithAttribute) != 0)
                    {
                        // the old code assigned this flag, which dropped the flags set before on the line
                        _lineState.Set(line, flags);
                    }
                    else
                    {
                        _lineState.SetFlags(line, flags);
                    }
                }
                newtags = new XClassificationSpans();
                var colors = result.Colors;
                for (int i = 0; i < colors.Count; i++)
                {
                    var color = colors[i];
                    newtags.Add(new TextSpan(color.Start, color.Length).ToClassificationSpan(snapshot, ClassificationTypeOf(color.Kind)));
                }
                var regions = result.Regions;
                for (int i = 0; i < regions.Count; i++)
                {
                    var region = regions[i];
                    regionTags.Add(new TextSpan(region.Start, region.Length).ToClassificationSpan(snapshot, region.IsStart ? xsharpRegionStart : xsharpRegionStop));
                }
                // the identifier index holds the ITokens: the core gives the indexes of the identifier tokens
                var identifiers = result.IdentifierPieces;
                int nextId = 0;
                int nextIdentifier = identifiers.Count > 0 ? identifiers[0] : -1;
                XKeyword kw;
                int iLastLine = -1;
                for (var iToken = 0; iToken < tokens.Count; iToken++)
                {
                    var token = tokens[iToken];
                    if (iToken == nextIdentifier)
                    {
                        var name = token.Text;
                        if (!ids.ContainsKey(name))
                        {
                            var xtokens = new List<IToken> { token };
                            ids.TryAdd(name, xtokens);
                        }
                        else
                        {
                            var xtokens = ids[name];
                            xtokens.Add(token);
                        }
                        nextId++;
                        nextIdentifier = nextId < identifiers.Count ? identifiers[nextId] : -1;
                    }
                    // store the tokens per line in a dictionary so we can quickly look them up
                    var line = token.Line - 1;  // VS Has 0 based line numbers
                    if (token.Line != iLastLine)
                    {
                        // register the type for the previous line
                        if (currentLine?.Count > 0 && _needsKeywords)
                        {
                            kw = XSharpLineKeywords.Tokens2Keyword(currentLine);
                            addKw(kw, iLastLine-1);
                        }
                        iLastLine = token.Line;
                        if (!lineTokens.ContainsKey(line))
                        {
                            currentLine = new List<IToken>();
                            lineTokens.Add(line, currentLine);
                        }
                    }
                    currentLine.Add(token);
                }
                // keep the lists for the next version (no new arrays per keystroke)
                _colorResult = result;
                if (currentLine?.Count > 0 && _needsKeywords)
                {
                    kw = XSharpLineKeywords.Tokens2Keyword(currentLine);
                    addKw(kw, iLastLine - 1);
                }

                _document.SetTokens(lineTokens);
                // The old path's token source of this version (the same token objects as the lists above)
                _document.SetTokenSource(source);
                _document.SetIdentifiers(ids);
            }
            else
            {
                newtags = _colorTags;
            }
            Logger.Information("-->> XSharpClassifier.BuildColorClassifications()");
            lock (gate)
            {
                _colorTags = newtags;
                _lexerRegions = regionTags;
            }
            Logger.Information("<<-- XSharpClassifier.BuildColorClassifications()");
            Debug("End building Classifications at {0}, version {1}", DateTime.Now, snapshot.Version.ToString());
            DumpColors(snapshot, newtags, regionTags);
            TriggerRepaint(snapshot);
        }

        /// <summary>The text the tokens of <paramref name="snapshot"/> were lexed from (kept by ClassifyBuffer), else the
        /// snapshot's text.</summary>
        private string GetLexedText(ITextSnapshot snapshot)
        {
            lock (gate)
            {
                if (_lexedSnapshot == snapshot && _lexedText != null)
                    return _lexedText;
            }
            return snapshot.GetText();
        }

        // Diagnostic. With XSHARP_COLOR_DUMP=<folder> every classification of a version writes
        // <folder>\<file name>.v<version>.txt (UTF-8, LF): one "start;length;type" line per color span in the order of the
        // classifier, then "L<line>;<LineFlags>" per line state entry (sorted by line), then "R<start>;<length>" per lexer
        // region tag. Without the variable nothing happens.
        private static readonly string _colorDumpFolder = Environment.GetEnvironmentVariable("XSHARP_COLOR_DUMP");

        private void DumpColors(ITextSnapshot snapshot, XClassificationSpans colors, IList<ClassificationSpan> regions)
        {
            if (string.IsNullOrEmpty(_colorDumpFolder))
                return;
            try
            {
                var inv = System.Globalization.CultureInfo.InvariantCulture;
                var sb = new System.Text.StringBuilder();
                foreach (var span in colors.Tags)
                {
                    sb.Append(span.Span.Start.Position.ToString(inv)).Append(';')
                        .Append(span.Span.Length.ToString(inv)).Append(';')
                        .Append(span.ClassificationType.Classification).Append('\n');
                }
                var lines = _lineState.Lines;
                foreach (var key in lines.Keys.OrderBy(k => k))
                {
                    sb.Append('L').Append(key.ToString(inv)).Append(';')
                        .Append(((int)lines[key]).ToString(inv)).Append('\n');
                }
                foreach (var span in regions)
                {
                    sb.Append('R').Append(span.Span.Start.Position.ToString(inv)).Append(';')
                        .Append(span.Span.Length.ToString(inv)).Append('\n');
                }
                WriteDump(snapshot, sb, "lexer");
            }
            catch (Exception e)
            {
                Logger.Exception(e, "XSharpClassifier.DumpColors");
            }
        }

        private void WriteDump(ITextSnapshot snapshot, System.Text.StringBuilder sb, string kind)
        {
            var inv = System.Globalization.CultureInfo.InvariantCulture;
            var name = System.IO.Path.GetFileName(_file?.FullPath ?? "unknown");
            System.IO.Directory.CreateDirectory(_colorDumpFolder);
            var path = System.IO.Path.Combine(_colorDumpFolder, name + ".v" + snapshot.Version.VersionNumber.ToString(inv) + ".txt");
            System.IO.File.WriteAllText(path, sb.ToString(), new System.Text.UTF8Encoding(false));
            // With the option off XSharp.Syntax.Ide must stay unloaded (checked in this process's AppDomain)
            bool ideLoaded = AppDomain.CurrentDomain.GetAssemblies().Any(a => string.Equals(a.GetName().Name, "XSharp.Syntax.Ide", StringComparison.OrdinalIgnoreCase));
            Logger.Information(FormattableString.Invariant($"XSharpClassifier.ColorDump v={snapshot.Version.VersionNumber} source={kind} XSharp.Syntax.Ide loaded={ideLoaded}"));
        }

        /// <summary>
        /// New path: the dump of an installed source: the spans GetClassificationSpans would return for
        /// the whole buffer of that version (computed for the dump only), in the format of DumpColors; the L lines from the
        /// version's own line state (its provider; every line asked once, lines 0..LineCount as the old pass), the R lines
        /// are the lexer regions stored for the editor.
        /// </summary>
        private void DumpSourceColors(InstalledSource installed, XSharpLineState lineState, IList<ClassificationSpan> regions)
        {
            if (string.IsNullOrEmpty(_colorDumpFolder))
                return;
            try
            {
                var inv = System.Globalization.CultureInfo.InvariantCulture;
                var sb = new System.Text.StringBuilder();
                var colors = UseSource(installed, s => ColorCore.ColorsOnLines(s, 0, s.LineCount - 1).ToList());
                foreach (var color in colors)
                {
                    sb.Append(color.Start.ToString(inv)).Append(';')
                        .Append(color.Length.ToString(inv)).Append(';')
                        .Append(ClassificationTypeOf(color.Kind).Classification).Append('\n');
                }
                if (lineState == null)
                {
                    // the buffer moved on before the install: the same provider on a line state of its own
                    lineState = new XSharpLineState();
                    lineState.SetProvider((int line, out bool final) =>
                    {
                        final = true;
                        return SourceFlags(installed, line);
                    });
                }
                int lineCount = installed.Snapshot.LineCount;
                for (int line = 0; line <= lineCount; line++)
                {
                    lineState.Get(line, out _);
                }
                var lines = lineState.Lines;
                foreach (var key in lines.Keys.OrderBy(k => k))
                {
                    sb.Append('L').Append(key.ToString(inv)).Append(';')
                        .Append(((int)lines[key]).ToString(inv)).Append('\n');
                }
                foreach (var span in regions)
                {
                    sb.Append('R').Append(span.Span.Start.Position.ToString(inv)).Append(';')
                        .Append(span.Span.Length.ToString(inv)).Append('\n');
                }
                WriteDump(installed.Snapshot, sb, NewPathSources.NameOf(installed.Effective.Kind));
            }
            catch (Exception e)
            {
                Logger.Exception(e, "XSharpClassifier.DumpSourceColors");
            }
        }

        public IList<ClassificationSpan> GetRegionTags()
        {
            Logger.Information($"-->> XSharpClassifier.GetRegionTags()");
            List<ClassificationSpan> result = new List<ClassificationSpan>();
            // The wait for the gate and the copy are logged apart, so a stall on recurrence names its part
            var watch = System.Diagnostics.Stopwatch.StartNew();
            double waitMs;
            lock (gate)
            {
                waitMs = watch.Elapsed.TotalMilliseconds;
                if (_lexerRegions != null)
                {
                    result.AddRange(_lexerRegions);
                }
                if (_parserRegions != null)
                {
                    result.AddRange(_parserRegions);
                }
            }
            Logger.Information(FormattableString.Invariant(
                $"<<-- XSharpClassifier.GetRegionTags() {result.Count} waitms={waitMs:F3} ms={watch.Elapsed.TotalMilliseconds:F3}"));
            return result;
        }

        public IList<ClassificationSpan> GetTags()
        {
            Logger.Information("-->> XSharpClassifier.GetTags()");
            IList<ClassificationSpan> ret;
            lock (gate)
            {
                ret = _colorTags.Tags;
            }
            Logger.Information("<<-- XSharpClassifier.GetTags()");
            return ret;
        }



#region IClassifier

#pragma warning disable 67

        /// <summary>
        /// An event that occurs when the classification of a span of text has changed.
        /// </summary>
        /// <remarks>
        /// This event gets raised if a non-text change would affect the classification in some way,
        /// for example typing /* would cause the classification to change in C# without directly
        /// affecting the span.
        /// </remarks>
        public event EventHandler<ClassificationChangedEventArgs> ClassificationChanged;
        public event EventHandler<EventArgs> LineStateChanged;

#pragma warning restore 67

        /// <summary>
        /// Gets all the <see cref="ClassificationSpan"/> objects that intersect with the given range of text.
        /// </summary>
        /// <remarks>
        /// This method scans the given SnapshotSpan for potential matches for this classification.
        /// In this instance, it classifies everything and returns each span as a new ClassificationSpan.
        /// </remarks>
        /// <param name="span">The span currently being classified.</param>
        /// <returns>A list of ClassificationSpans that represent spans identified to be of this classification.</returns>
        public IList<ClassificationSpan> GetClassificationSpans(SnapshotSpan span)
        {
            // Todo:
            // We can probably avoid building all tags in BuildColorClassifications.
            // and directly create the necessary tags here from the List
            // In that case we need to keep a reference to the tokenstream in stead of the tags
            // There also must be a smart way to find the first matching tag.
            var installed = System.Threading.Volatile.Read(ref _installed);
            if (installed != null)
            {
                // The cost of every call is part of the version's color cost (UI thread)
                var start = System.Diagnostics.Stopwatch.GetTimestamp();
                try
                {
                    return GetSourceClassificationSpans(installed, span);
                }
                finally
                {
                    AddCost(installed, System.Diagnostics.Stopwatch.GetTimestamp() - start);
                }
            }
            var result = new List<ClassificationSpan>();
            var tags = _colorTags;
            if (tags.Count == 0)
                return result;
            int iStart = span.Start.GetContainingLine().LineNumber;
            int iEnd = span.End.GetContainingLine().LineNumber;
            for (int i = iStart; i <= iEnd; i++)
            {
                var tagsForLine = tags.GetItemsForLine(i);
                // Use the Span.Span property to avoid the check for the same Snapshot
                if (tagsForLine != null)
                {
                    result.AddRange(tagsForLine);
                }
            }
            return result;
        }

        /// <summary>
        /// The colors of the lines of <paramref name="span"/> on demand from the
        /// installed source. A span of a newer snapshot (typing faster than the parse) is translated back to the source's
        /// snapshot, classified there and the spans are translated forward; a span whose text was deleted meanwhile gets
        /// no colors (the repaint after the next parse supplies them).
        /// </summary>
        private IList<ClassificationSpan> GetSourceClassificationSpans(InstalledSource installed, SnapshotSpan span)
        {
            var result = new List<ClassificationSpan>();
            try
            {
                var target = installed.Snapshot;
                var requested = span.Snapshot;
                SnapshotSpan local;
                if (requested == target)
                {
                    local = span;
                }
                else
                {
                    if (requested.TextBuffer != target.TextBuffer)
                        return result;
                    local = span.TranslateTo(target, SpanTrackingMode.EdgeInclusive);
                }
                int firstLine = local.Start.GetContainingLine().LineNumber;
                int lastLine = local.End.GetContainingLine().LineNumber;
                if (installed.Kind == SourceKind.Tree)
                    NotePainted(installed, firstLine, lastLine);
                var colors = UseSource(installed, s => ColorCore.ColorsOnLines(s, firstLine, lastLine).ToList());
                int length = target.Length;
                foreach (var color in colors)
                {
                    int start = Math.Min(Math.Max(color.Start, 0), length);
                    int end = Math.Min(Math.Max(color.Start + color.Length, start), length);
                    var colorSpan = new SnapshotSpan(target, start, end - start);
                    if (requested != target)
                    {
                        var translated = colorSpan.TranslateTo(requested, SpanTrackingMode.EdgeExclusive);
                        if (translated.Length == 0 && colorSpan.Length > 0)
                            continue;   // deleted meanwhile
                        colorSpan = translated;
                    }
                    result.Add(new ClassificationSpan(colorSpan, ClassificationTypeOf(color.Kind)));
                }
            }
            catch (Exception e)
            {
                Logger.Exception(e, "XSharpClassifier.GetClassificationSpans");
                result.Clear();
            }
            return result;
        }

#endregion

        static internal XSharpClassifier Create(ITextBuffer buffer, IClassificationTypeRegistryService registry, ITextDocumentFactoryService factory)
        {
            XSharpClassifier colorizer = buffer.Properties.GetOrCreateSingletonProperty(
                () => new XSharpClassifier(buffer, registry, factory));
            return colorizer;
        }

        internal static void Debug(string msg, params object[] o)
        {
            Logger.Information(string.Format("XSharpClassifier: " + msg, o));
        }
    }


    internal class XClassificationSpans
    {
        private readonly IList<ClassificationSpan> _tags;
        private readonly object gate = new object();
        private readonly IDictionary<int, List<ClassificationSpan>> _hash;
        private readonly IList<ClassificationSpan> _multilineTokens;
        internal XClassificationSpans()
        {
            lock (gate)
            {
                _tags = new List<ClassificationSpan>();
                _hash = new Dictionary<int, List<ClassificationSpan>>();
                _multilineTokens = new List<ClassificationSpan>();
            }
        }
        internal void Add(ClassificationSpan span)
        {
            lock (gate)
            {
                _tags.Add(span);
                int start = span.Span.Start.GetContainingLine().LineNumber;
                int end = span.Span.End.GetContainingLine().LineNumber;
                if (end > start)
                {
                    _multilineTokens.Add(span);
                }
                else
                {
                    if (!_hash.ContainsKey(start))
                    {
                        _hash.Add(start, new List<ClassificationSpan>());
                    }
                    _hash[start].Add(span);
                }
            }
        }

        internal List<ClassificationSpan> GetItemsForLine(int line)
        {
            lock (gate)
            {
                List<ClassificationSpan> result;
                {
                    if (_hash.ContainsKey(line))
                    {
                        result = _hash[line];
                    }
                    else
                    {
                        result = new List<ClassificationSpan>();
                    }
                }
                if (_multilineTokens.Count > 0)
                {
                    List<ClassificationSpan> multi = null;
                    foreach (var span in _multilineTokens)
                    {

                        if (span.Span.Start.GetContainingLine().LineNumber <= line && span.Span.End.GetContainingLine().LineNumber >= line)
                        {
                            if (multi == null)
                                multi = new List<ClassificationSpan>();
                            multi.Add(span);
                        }
                    }
                    if (multi?.Count > 0)
                    {
                        if (result.Count == 0)
                        {
                            result = multi;
                        }
                        else
                        {
                            multi.AddRange(result);
                            result = multi;
                        }
                    }
                }
                return result;
            }
        }
        internal int Count
        {
            get
            {
                lock (gate)
                {
                    return _tags.Count;
                }
            }
        }
        internal IList<ClassificationSpan> Tags
        {
            get
            {
                lock (gate)
                {
                    var tags = new ClassificationSpan[_tags.Count];
                    _tags.CopyTo(tags, 0);
                    return tags;
                }
            }
        }
    }
}

