//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics;
using System.Linq;
using System.Threading.Tasks;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;

namespace XSharp.Syntax.Ide
{
    /// <summary>
    /// The new parser for the VS code model: one source text and its incremental syntax tree,
    /// with the outline model of the current tree. Not thread-safe per instance; different instances may be used in
    /// parallel. A failed parse never throws: it returns a result whose <see cref="IdeFile.Crash"/> is set, and the next
    /// <see cref="Update"/> parses the whole text again.
    /// </summary>
    public sealed class XsIdeDocument
    {
        private readonly IdeParseOptions _options;
        private readonly XSharpParseOptions _parseOptions;
        private SourceText _text;
        private XsSyntaxTree _tree;

        // the member fragments of the current tree; null when the last build was a full one
        private FragmentCache _fragments;

        private XsIdeDocument(string text, IdeParseOptions options)
        {
            _options = options;
            _parseOptions = MapOptions(options);
            _text = SourceText.From(text ?? "");
        }

        /// <summary>The dialects the new parser supports in the IDE: Core, VO, XPP, Harbour and FoxPro (Vulcan and XBaseNet stay on the old parser).</summary>
        public static bool Supports(string dialect)
            => string.Equals(dialect, "Core", StringComparison.OrdinalIgnoreCase)
            || string.Equals(dialect, "VO", StringComparison.OrdinalIgnoreCase)
            || string.Equals(dialect, "XPP", StringComparison.OrdinalIgnoreCase)
            || string.Equals(dialect, "Harbour", StringComparison.OrdinalIgnoreCase)
            || string.Equals(dialect, "FoxPro", StringComparison.OrdinalIgnoreCase);

        private static int s_fullParses;

        /// <summary>
        /// Diagnostics and tests: the full parses (<see cref="Parse"/>) so far, process wide; Find All References
        /// parses each file once on the new path.
        /// </summary>
        internal static int FullParses => System.Threading.Volatile.Read(ref s_fullParses);

        /// <summary>A full parse of <paramref name="text"/>.</summary>
        public static XsIdeDocument Parse(string text, IdeParseOptions options)
        {
            if (options == null)
            {
                throw new ArgumentNullException(nameof(options));
            }
            if (options.SkipBodies && (options.Blocks || options.Locals || options.Unsupported))
            {
                // blocks, locals and the unsupported regions read the bodies that SkipBodies leaves unparsed
                throw new ArgumentException("SkipBodies is valid only with Blocks, Locals and Unsupported off.", nameof(options));
            }
            System.Threading.Interlocked.Increment(ref s_fullParses);
            // a private copy: the caller's options may change later, which must not get around the check above
            var doc = new XsIdeDocument(text, options.Clone());
            doc.Current = doc.Reparse();
            return doc;
        }

        /// <summary>
        /// No old-lexer fallback (N1 colors, N3): the token view of <paramref name="text"/> from the new lexer alone, for the
        /// colors of a file the parser fails on. The whole text is lexed with the preprocessor as <see cref="Parse"/> lexes it (the
        /// options and SourcePath of <paramref name="options"/>; code an #if excludes is excluded), and no parser runs: the pieces are
        /// the lexer's tokens, without the tree's decisions (the RSHIFT of two GT tokens, zero-width tokens the parser creates, the
        /// text lines of a TEXT block). <see cref="IdeTokenView.LexLine(string, int)"/> and <see cref="IdeTokenView.WithUdcRules"/>
        /// work as on a parsed view (<see cref="UdcDocumentRules.Of(IdeTokenView)"/> gives its rules). Never null. A failure of the
        /// native lexer (traced and counted once by the lexer) gives a view without code pieces (the text as whitespace and line
        /// breaks, the end of file piece last), never an exception and never today's lexer; other exceptions propagate.
        /// </summary>
        public static IdeTokenView LexOnly(string text, IdeParseOptions options)
        {
            if (options == null)
            {
                throw new ArgumentNullException(nameof(options));
            }
            var tree = XsSyntaxTree.LexOnly(SourceText.From(text ?? ""), MapOptions(options), options.SourcePath ?? "", options.Lexer);
            return new IdeTokenView(tree);
        }

        /// <summary>
        /// Tests only: until disposed, every native whole-file lex of the calling thread throws (XsLex.NativeFailureHook),
        /// as a native-lexer bug would; for the LanguageService tests, which do not see XSharp.CodeAnalysis internals.
        /// </summary>
        internal static IDisposable NativeLexerFailureForTests()
        {
            InternalSyntax.XsLex.NativeFailureHook = _ => throw new InvalidOperationException("forced native lexer failure");
            return new NativeFailureScope();
        }

        private sealed class NativeFailureScope : IDisposable
        {
            public void Dispose() => InternalSyntax.XsLex.NativeFailureHook = null;
        }

        /// <summary>The depth of the <see cref="CachedUdcRulesOnly"/> scopes of this thread.</summary>
        [ThreadStatic]
        private static int t_cachedUdcRulesOnly;

        /// <summary>
        /// A scope of the calling thread in which every <see cref="Parse"/> and <see cref="Update"/> takes the
        /// document's UDC rule set only when it is cached and never builds it; otherwise the result's rules are pending
        /// (<see cref="IdeParseResult.UdcRulesPending"/>: nothing claimed, no XS9002), and the caller builds them in the background
        /// (<see cref="UdcDocumentRules.EnsureBuilt"/>) and parses again. For a parse on the UI thread. Scopes nest; dispose on the
        /// thread that opened it.
        /// </summary>
        public static IDisposable CachedUdcRulesOnly()
        {
            t_cachedUdcRulesOnly++;
            return new CachedOnlyScope();
        }

        private sealed class CachedOnlyScope : IDisposable
        {
            private bool _disposed;

            public void Dispose()
            {
                if (!_disposed)
                {
                    _disposed = true;
                    t_cachedUdcRulesOnly--;
                }
            }
        }

        /// <summary>
        /// Builds the UDC header layer of <paramref name="options"/> (dialect, options, the standard header found
        /// from the document's folder; no directives) on a thread-pool thread, so the first parse of a document needs only its file
        /// layer. An exception of the build is observed and dropped (the failure latch keeps it for the parse).
        /// </summary>
        public static Task WarmUdcHeader(IdeParseOptions options)
        {
            if (options == null)
            {
                throw new ArgumentNullException(nameof(options));
            }
            var copy = options.Clone();
            return Task.Run(() =>
            {
                try
                {
                    InternalSyntax.XsUdcRuleSets.GetOrBuild(MapOptions(copy), copy.SourcePath ?? "", Array.Empty<InternalSyntax.XsUdcDirective>(), out _, out _, copy.Lexer);
                }
                catch (Exception)
                {
                    // dropped: the parse that needs the layer gets the latched failure (C4)
                }
            });
        }

        /// <summary>The model of the current text.</summary>
        public IdeParseResult Current { get; private set; }

        /// <summary>The current text.</summary>
        public string Text => _text.ToString();

        /// <summary>The syntax tree of the current text (null after a failed parse); for the bench's skim check.</summary>
        internal XsSyntaxTree Tree => _tree;

        /// <summary>Applies <paramref name="changes"/> in order and reparses incrementally (fully after a failed parse).</summary>
        public IdeParseResult Update(IReadOnlyList<IdeTextChange> changes)
        {
            if (changes == null)
            {
                throw new ArgumentNullException(nameof(changes));
            }
            var changed = _text;
            foreach (var c in changes)
            {
                changed = ApplyChange(changed, c);
            }
            _text = Flatten(_text, changed);
            Current = Reparse();
            return Current;
        }

        /// <summary>
        /// The changed text as a plain string text that still knows its change ranges against <paramref name="old"/>, so the
        /// incremental parser sees the edit. WithChanges builds a CompositeText, and Roslyn's CompositeTextLineInfo.IndexOf
        /// answers the wrong line after a segment that starts with the LF of a split CRLF (deleting the CR); the adapter's
        /// line lookups then threw.
        /// </summary>
        /// <summary>
        /// <paramref name="change"/> applied to <paramref name="text"/> as a plain string text that knows its change range,
        /// without SourceText.WithChanges: that builds a CompositeText of segments, and Roslyn's
        /// CompositeText.RemoveSplitLineBreaksAndEmptySegments throws ArgumentOutOfRangeException when a later change of the same
        /// update meets such a composite around a CR and an LF. <see cref="Flatten"/> joins the ranges of the chain afterwards.
        /// </summary>
        private static SourceText ApplyChange(SourceText text, IdeTextChange change)
        {
            var newText = change.NewText ?? string.Empty;
            var old = text.ToString();
            var result = string.Concat(old.Substring(0, change.Start), newText, old.Substring(change.Start + change.OldLength));
            var range = new TextChangeRange(new TextSpan(change.Start, change.OldLength), newText.Length);
            return new ChangedText(text, SourceText.From(result), ImmutableArray.Create(range));
        }

        private static SourceText Flatten(SourceText old, SourceText changed)
        {
            if (ReferenceEquals(old, changed))
            {
                return old;
            }
            var ranges = changed.GetChangeRanges(old).ToImmutableArray();
            return new ChangedText(old, SourceText.From(changed.ToString()), ranges);
        }

        /// <summary>
        /// Widens [<paramref name="low"/>, <paramref name="high"/>) to the part of <paramref name="newNode"/> (at
        /// <paramref name="start"/> in the new text) whose green nodes are not the instances of <paramref name="oldNode"/>.
        /// An incremental reparse reuses every green entity outside the re-parsed one, so the walk follows the one changed
        /// child per level (reference-equal children are skipped from both ends) and stops where more than one child changed.
        /// </summary>
        private static void NotReused(GreenNode oldNode, GreenNode newNode, int start, ref int low, ref int high)
        {
            while (true)
            {
                if (ReferenceEquals(oldNode, newNode))
                {
                    return;
                }
                if (oldNode == null || newNode == null || oldNode.IsToken || newNode.IsToken || oldNode.RawKind != newNode.RawKind)
                {
                    Mark(start, newNode?.FullWidth ?? 0, ref low, ref high);
                    return;
                }
                int oldCount = oldNode.SlotCount, newCount = newNode.SlotCount;
                int prefix = 0;
                while (prefix < oldCount && prefix < newCount && ReferenceEquals(oldNode.GetSlot(prefix), newNode.GetSlot(prefix)))
                {
                    prefix++;
                }
                int suffix = 0;
                while (suffix < oldCount - prefix && suffix < newCount - prefix
                    && ReferenceEquals(oldNode.GetSlot(oldCount - 1 - suffix), newNode.GetSlot(newCount - 1 - suffix)))
                {
                    suffix++;
                }
                int position = start;
                for (int i = 0; i < prefix; i++)
                {
                    position += newNode.GetSlot(i)?.FullWidth ?? 0;
                }
                if (oldCount - prefix - suffix == 1 && newCount - prefix - suffix == 1)
                {
                    oldNode = oldNode.GetSlot(prefix);
                    newNode = newNode.GetSlot(prefix);
                    start = position;
                    continue;
                }
                int width = 0;
                for (int i = prefix; i < newCount - suffix; i++)
                {
                    width += newNode.GetSlot(i)?.FullWidth ?? 0;
                }
                Mark(position, width, ref low, ref high);
                return;
            }
        }

        private static void Mark(int start, int width, ref int low, ref int high)
        {
            low = Math.Min(low, start);
            high = Math.Max(high, start + width);
        }

        private IdeParseResult Reparse()
        {
            var stats = new IdeUpdateStats();
            try
            {
                int gen0 = GC.CollectionCount(0), gen1 = GC.CollectionCount(1), gen2 = GC.CollectionCount(2);
                var watch = Stopwatch.StartNew();
                var oldTree = _tree;
                // inside CachedUdcRulesOnly (the UI thread) the parse never builds the UDC rule set
                var udcMode = t_cachedUdcRulesOnly > 0 ? InternalSyntax.XsUdcRulesMode.CachedOnly : InternalSyntax.XsUdcRulesMode.Build;
                // a skimming document parses in full on every update, skimming again; the tree does that
                // itself in ParseIncremental, which never reuses unparsed nodes; the tree carries the lexer to its reparses
                _tree = _tree == null
                    ? XsSyntaxTree.ParseText(_text, _parseOptions, XsParseMode.Ide, _options.SourcePath ?? "", _options.SkipBodies, udcMode, _options.Lexer)
                    : _tree.ParseIncremental(_text, udcMode);
                watch.Stop();
                stats.ReparseMs = watch.Elapsed.TotalMilliseconds;
                stats.Gen0 = GC.CollectionCount(0) - gen0;
                stats.Gen1 = GC.CollectionCount(1) - gen1;
                stats.Gen2 = GC.CollectionCount(2) - gen2;
                stats.Incremental = _tree.LastParseWasIncremental;
                if (stats.Incremental && oldTree != null)
                {
                    int low = int.MaxValue, high = -1;
                    NotReused(oldTree.Root.Green, _tree.Root.Green, 0, ref low, ref high);
                    stats.ReparsedStart = high < 0 ? 0 : low;
                    stats.ReparsedLength = high < 0 ? 0 : high - low;
                }
                stats.SkippedBodies = _tree.SkippedBodies;
                stats.FullBodies = _tree.FullBodies;

                gen0 = GC.CollectionCount(0);
                gen1 = GC.CollectionCount(1);
                gen2 = GC.CollectionCount(2);
                watch.Restart();
                var options = new IdeOptions
                {
                    Dialect = _options.Dialect,
                    SourcePath = _options.SourcePath,
                    Blocks = _options.Blocks,
                    Locals = _options.Locals,
                    Unsupported = _options.Unsupported,
                    NativeLexer = _options.NativeLexer,
                };
                IdeFile file = null;
                IReadOnlyList<IdeComment> comments = null;
                IReadOnlyList<int> directiveStarts = null;
                // an incremental reparse with Locals off joins the fragments of the members, reusing those
                // of the previous update; a full parse or reparse and Locals on build the tree in full and empty the cache
                if (stats.Incremental && !_options.Locals)
                {
                    var next = new FragmentCache();
                    try
                    {
                        var parts = FragmentBuilder.Build(_tree, options, _options.Comments, _fragments ?? new FragmentCache(), next, stats);
                        watch.Stop();
                        if (_options.VerifyReuse)
                        {
                            // a difference throws ReuseVerificationException: not a reuse fallback but a crash
                            FragmentBuilder.Verify(_tree, options, _options.Comments, parts);
                        }
                        file = parts.File;
                        comments = parts.Comments;
                        directiveStarts = parts.DirectiveStarts;
                        _fragments = next;
                    }
                    catch (Exception e) when (!(e is ReuseVerificationException))
                    {
                        // the reuse fallback: the same tree in full, in this call
                        _fragments = null;
                        stats.FragmentsReused = 0;
                        stats.FragmentsBuilt = 0;
                        stats.ReuseFallbacks = 1;
                        watch.Start();
                    }
                }
                else
                {
                    _fragments = null;
                }
                if (file == null)
                {
                    var scan = TreeScan.Of(_tree);
                    var starts = options.Blocks ? new List<int>() : null;
                    file = XsIdeAdapter.Build(_tree, options, scan, starts);
                    comments = _options.Comments ? CommentsOf(_tree, scan) : Array.Empty<IdeComment>();
                    directiveStarts = starts;
                }
                watch.Stop();
                stats.AdapterMs = watch.Elapsed.TotalMilliseconds;
                stats.AdapterGen0 = GC.CollectionCount(0) - gen0;
                stats.AdapterGen1 = GC.CollectionCount(1) - gen1;
                stats.AdapterGen2 = GC.CollectionCount(2) - gen2;
                return new IdeParseResult(file, _tree.IncludeFiles, comments, stats, _tree, directiveStarts);
            }
            catch (Exception e)
            {
                _tree = null;
                _fragments = null;
                var file = new IdeFile
                {
                    Path = string.IsNullOrEmpty(_options.SourcePath) ? null : _options.SourcePath,
                    Dialect = _options.Dialect,
                    Crash = e.ToString(),
                };
                return new IdeParseResult(file, Array.Empty<string>(), Array.Empty<IdeComment>(), stats, null);
            }
        }

        /// <summary>
        /// The comments XsParser reads for its comment tasks, in document order: the comment trivia of active code (not the
        /// XML doc comments, which XsParser's token list has on the XMLDOC channel), and the comment tokens inside
        /// preprocessor lines, skipped tokens, the command text of a UDC rule and code an #ifdef excludes (lexed again with <see cref="SourceLexer"/>; in excluded
        /// code XsParser sees every comment token, its preprocessor moved them to the DEFOUT channel).
        /// </summary>
        internal static List<IdeComment> CommentsOf(XsSyntaxTree tree, TreeScan scan)
        {
            var text = tree.Text;
            var result = new List<IdeComment>();
            void Add(string commentText, int start, bool multiLine, bool inactive)
            {
                var position = text.Lines.GetLinePosition(start);
                result.Add(new IdeComment { Text = commentText, Line = position.Line + 1, Column = position.Character, MultiLine = multiLine, Inactive = inactive });
            }
            for (int i = 0; i < scan.Items.Count; i++)
            {
                var item = scan.Items[i];
                switch (item.Kind)
                {
                    case XsSyntaxKind.SingleLineCommentTrivia:
                    case XsSyntaxKind.MultiLineCommentTrivia:
                        Add(scan.TextOf(i), item.Start, item.Kind == XsSyntaxKind.MultiLineCommentTrivia, false);
                        break;
                    case XsSyntaxKind.DisabledTextTrivia:
                    case XsSyntaxKind.PreprocessorLineTrivia:
                    case XsSyntaxKind.SkippedTokensTrivia:
                    case XsSyntaxKind.NestingTooDeepTrivia:
                    case XsSyntaxKind.CommandTextTrivia:
                        bool inactive = item.Kind == XsSyntaxKind.DisabledTextTrivia;
                        foreach (var token in scan.TokensOf(i))
                        {
                            if (XSharpLexer.IsComment(token.Type) && (inactive || token.Channel != XSharpLexer.XMLDOCCHANNEL))
                            {
                                Add(token.Text, token.Start, token.Type == XSharpLexer.ML_COMMENT, inactive);
                            }
                        }
                        break;
                }
            }
            return result;
        }

        /// <summary>
        /// The parse options of the project's option values, mapped as XSharp.VSParser's
        /// CSharpParseOptions.FromVsValues does: "d:" values are preprocessor symbols, every other value goes through the
        /// command line parser's X# switch handling.
        /// </summary>
        internal static XSharpParseOptions MapOptions(IdeParseOptions options)
        {
            var values = options.VsValues ?? Array.Empty<string>();
            if (!values.Any(v => v != null && v.StartsWith("dialect:", StringComparison.OrdinalIgnoreCase)))
            {
                values = values.Concat(new[] { "dialect:" + (options.Dialect ?? "Core") }).ToList();
            }
            var parser = XSharpCommandLineParser.Default;
            var diagnostics = new List<Diagnostic>();
            var defines = new List<string>();
            parser.ResetXSharpCommandlineOptions();
            foreach (var option in values)
            {
                if (string.IsNullOrEmpty(option))
                {
                    continue;
                }
                string name, value;
                var pos = option.IndexOf(':');
                if (pos > 0)
                {
                    name = option.Substring(0, pos);
                    value = option.Substring(pos + 1);
                }
                else
                {
                    name = option;
                    value = "";
                }
                name = name.ToLowerInvariant();
                if (name == "d")
                {
                    defines.AddRange(value.Split(new[] { ';' }, StringSplitOptions.RemoveEmptyEntries));
                }
                else
                {
                    parser.ParseXSharpArgument(ref name, ref value, "", diagnostics);
                }
            }
            var xoptions = parser.XSharpSpecificCompilationOptions;
            return XSharpParseOptions.Default.WithPreprocessorSymbols(defines).WithXSharpSpecificOptions(xoptions);
        }
    }
}
