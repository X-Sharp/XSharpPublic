//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using Microsoft.VisualStudio.Language.Intellisense;
using Microsoft.VisualStudio.Text;
using Microsoft.VisualStudio.Text.Editor;
using Microsoft.VisualStudio.TextManager.Interop;
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Collections.ObjectModel;
using System.Linq;
using System.Windows.Controls;
using XSharpModel;
using static XSharp.Parser.VsParser;
using XSharp.Support;
using XSharp.LanguageService.Colorizer;
namespace XSharp.LanguageService
{
    /// <summary>
    /// This type stores tokens and the snapshot that they are based on the TextBuffer of an open editor window
    /// It also stores (after parsing) the list of Entities in the buffer
    /// </summary>
    internal class XDocument : IErrorListener
    {
        public XDocument(ITextBuffer buffer, IList<IToken> tokens, ITextSnapshot snapshot)
        {
            _buffer = buffer;
            _tokens = tokens;
            _snapShot = snapshot;
            _entities = new List<XSourceEntity>();
            _blocks = new List<XSourceBlock>();
            _tokensPerLine = new Dictionary<int, IList<IToken>>();
            _lineState = new XSharpLineState();
            _identifiers = new ConcurrentDictionary<string, IList<IToken>>(StringComparer.OrdinalIgnoreCase);
        }

        #region fields
        private readonly IList<IToken> _tokens;
        // Replaced as a whole (copy on write), never changed after it is published: a reader enumerating Entities or
        // Blocks on the UI thread (the keyword matching tagger) never sees a list being cleared and refilled by a parse
        private volatile IList<XSourceEntity> _entities;
        private readonly Dictionary<int, IList<IToken>> _tokensPerLine;
        private XSharpLineState _lineState;
        private ITextSnapshot _snapShot;
        private readonly ConcurrentDictionary<string, IList<IToken>> _identifiers;
        private readonly ITextBuffer _buffer;
        private volatile IList<XSourceBlock> _blocks;

        // New path: the version's tokens are lexed on the first access of a whole-file accessor
        // (Tokens, TokensPerLine; not Identifiers, see below); null when the tokens are there
        private Action<XDocument, ITextSnapshot> _materialize;
        private readonly object _lazyGate = new object();
        // New path: the identifier index of a lazy version, built from the version's token source
        // on the first request (the builder is set when the source is installed) and kept for the version
        private Func<IDictionary<string, IList<IToken>>> _identifierBuilder;
        private IDictionary<string, IList<IToken>> _sourceIdentifiers;
        // The identifier index of the version before the lazy one, for IdentifierSpelling while the lazy version has none yet
        private Lazy<IDictionary<string, IList<IToken>>> _previousIdentifiers;
        private static readonly IDictionary<string, IList<IToken>> _noIdentifiers =
            new ReadOnlyDictionary<string, IList<IToken>>(new Dictionary<string, IList<IToken>>());
        // Old path: the LexerTokenSource of the version BuildColorClassifications classified, and its snapshot (lock(this))
        private LexerTokenSource _tokenSource;
        private ITextSnapshot _tokenSourceSnapshot;
        // Document-token reads on the new path are counted (oldlex=) and the first one logs its caller;
        // unset on the old path (option off: nothing counted, nothing logged)
        private readonly OldLexProbe _oldLex = new OldLexProbe(IsProbeFrame, message => Logger.Information(message));

        #endregion
        #region Properties
        internal IList<IToken> Tokens
        {
            get
            {
                _oldLex.Count(nameof(Tokens));
                EnsureTokens();
                return _tokens;
            }
        }
        internal ITextSnapshot SnapShot => _snapShot;
        internal IList<XSourceEntity> Entities => _entities;
        internal Dictionary<int, IList<IToken>> TokensPerLine
        {
            get
            {
                _oldLex.Count(nameof(TokensPerLine));
                EnsureTokens();
                return _tokensPerLine;
            }
        }
        internal XSharpLineState LineState => _lineState;
        internal IDictionary<string, IList<IToken>> Identifiers
        {
            get
            {
                // A lazy version is never lexed for its identifiers
                if (IsLazy)
                    return SourceIdentifiers();
                return _identifiers;
            }
        }
        /// <summary>
        /// The spelling of <paramref name="id"/> for the identifier case of the formatter: its first occurrence in the
        /// identifier index (<see cref="Identifiers"/>), else <paramref name="id"/>. While a lazy version has no index yet (from
        /// PrepareTreeVersion until its source is installed) the index of the version before is used, as the old path keeps it:
        /// a format in that window would otherwise skip the fix, and nothing formats the line again.
        /// </summary>
        internal string IdentifierSpelling(string id)
        {
            if (Identifiers.TryGetValue(id, out var list) && list.Count > 0)
                return list[0].Text;
            Lazy<IDictionary<string, IList<IToken>>> previous;
            lock (this)
            {
                if (_materialize == null || _identifierBuilder != null || _sourceIdentifiers != null)
                    return id;
                previous = _previousIdentifiers;
            }
            if (previous != null && previous.Value.TryGetValue(id, out list) && list.Count > 0)
                return list[0].Text;
            return id;
        }

        /// <summary>The tokens of the current version are not lexed yet (new path).</summary>
        internal bool IsLazy => System.Threading.Volatile.Read(ref _materialize) != null;
        internal IList<XSourceBlock> Blocks => _blocks;
        internal ITextBuffer Buffer => _buffer;
        internal IVsExpansionSession ExpansionSession { get; set; }
        internal ICompletionSession CompletionSession { get; set; }
        internal XSharpFormattingCommandHandler FormattingCommandHandler {get; set;}
        internal bool SignatureStarting { get; set; }

        #endregion


        internal void Clear()
        {

            lock (this)
            {
                // an old lex of the version (ClassifyBuffer, the new path's fallback): its reads are the old path's
                _oldLex.Set(null);
                _materialize = null;
                _identifierBuilder = null;
                _sourceIdentifiers = null;
                _previousIdentifiers = null;
                _tokenSource = null;
                _tokenSourceSnapshot = null;
                _tokens.Clear();
                _identifiers.Clear();
                _lineState.Clear();
                _tokensPerLine.Clear();
                _entities = new List<XSourceEntity>();
                _blocks = new List<XSourceBlock>();
            }
        }

        internal bool HasLineState(int line, LineFlags flag)
        {
            return LineState.Get(line, out var flags) && flags.HasFlag(flag);
        }
        internal bool LineAfterAttribute(int line)
        {
            while (line > 0)
            {
                line -= 1;
                LineState.Get(line, out var flags);
                if (flags.HasFlag(LineFlags.StartsWithAttribute))
                    return true;
                if (!flags.HasFlag(LineFlags.IsContinued))
                    return false;
            }
            return false;
        }
        internal void SetTokens(Dictionary<int, IList<IToken>> tokens)
        {
            lock (this)
            {
                _tokensPerLine.Clear();
                _tokensPerLine.AddRange(tokens);
            }
        }

        internal void SetBlocks(IList<XSourceBlock> blocks)
        {
            lock (this)
            {
                _blocks = new List<XSourceBlock>(blocks);
            }
        }

        internal void SetState(XSharpLineState state, ITextSnapshot ss)
        {
            lock (this)
            {
                _lineState = state;
                _snapShot = ss;
            }
        }

        internal void SetIdentifiers(ConcurrentDictionary<string, IList<IToken>> ids)
        {
            lock (this)
            {
                _identifiers.Clear();
                _identifiers.AddRange(ids);
            }
        }

        internal void SetEntities(IList<XSourceEntity> entities)
        {
            lock (this)
            {
                this._entities = new List<XSourceEntity>(entities);
            }
        }
        internal void SetTokens(IList<IToken> tokens, ITextSnapshot ss)
        {
            lock (this)
            {
                _tokens.Clear();
                _tokens.AddRange(tokens);
                _snapShot = ss;
            }
        }

        /// <summary>
        /// New path: makes <paramref name="ss"/> the current version without lexing it. The tokens, the tokens per
        /// line and the identifiers are filled by <paramref name="materialize"/> on the first access of a whole-file
        /// accessor (it calls <see cref="SetMaterialized"/>); the line accessors lex only their line until then.
        /// </summary>
        internal void SetLazy(ITextSnapshot ss, XSharpLineState state, Action<XDocument, ITextSnapshot> materialize)
        {
            lock (this)
            {
                // The index of the version replaced here (built, buildable or materialized) for IdentifierSpelling; a
                // version that had none keeps the one before
                var known = _sourceIdentifiers;
                var builder = _identifierBuilder;
                if (known != null)
                {
                    _previousIdentifiers = new Lazy<IDictionary<string, IList<IToken>>>(() => known);
                }
                else if (builder != null)
                {
                    _previousIdentifiers = new Lazy<IDictionary<string, IList<IToken>>>(builder);
                }
                else if (_materialize == null && _identifiers.Count > 0)
                {
                    var copy = new Dictionary<string, IList<IToken>>(_identifiers, StringComparer.OrdinalIgnoreCase);
                    _previousIdentifiers = new Lazy<IDictionary<string, IList<IToken>>>(() => copy);
                }
                _tokens.Clear();
                _identifiers.Clear();
                _tokensPerLine.Clear();
                _lineState = state;
                _snapShot = ss;
                _materialize = materialize;
                _identifierBuilder = null;
                _sourceIdentifiers = null;
                _tokenSource = null;
                _tokenSourceSnapshot = null;
            }
        }

        /// <summary>
        /// New path: <paramref name="build"/> builds the identifier index of the lazy version <paramref name="ss"/>
        /// from its installed token source. Ignored when <paramref name="ss"/> is no longer the current version.
        /// </summary>
        internal void SetIdentifierSource(ITextSnapshot ss, Func<IDictionary<string, IList<IToken>>> build)
        {
            lock (this)
            {
                if (_snapShot == ss && _materialize != null)
                {
                    _identifierBuilder = build;
                    _sourceIdentifiers = null;
                }
            }
        }

        /// <summary>
        /// The identifier index of a lazy version: built once from its token source, and EMPTY (not the previous version's
        /// index, which the old path keeps while the classifier is behind) from PrepareTreeVersion until the version's source
        /// is installed. A consumer in that window finds no identifier (a missing highlight); the identifier case of the
        /// formatter reads <see cref="IdentifierSpelling"/>, which falls back to the version before. The build runs
        /// outside lock(this).
        /// </summary>
        private IDictionary<string, IList<IToken>> SourceIdentifiers()
        {
            Func<IDictionary<string, IList<IToken>>> build;
            lock (this)
            {
                if (_sourceIdentifiers != null)
                    return _sourceIdentifiers;
                build = _identifierBuilder;
            }
            if (build == null)
                return _noIdentifiers;
            var ids = build();
            lock (this)
            {
                if (ReferenceEquals(_identifierBuilder, build))
                    _sourceIdentifiers = ids;
            }
            return ids;
        }

        /// <summary>Stores the tokens that the lazy lex of <paramref name="ss"/> produced, unless the version changed meanwhile.</summary>
        internal bool SetMaterialized(ITextSnapshot ss, IList<IToken> tokens, Dictionary<int, IList<IToken>> tokensPerLine, IDictionary<string, IList<IToken>> identifiers)
        {
            lock (this)
            {
                if (_snapShot != ss || _materialize == null)
                    return false;
                _tokens.Clear();
                _tokens.AddRange(tokens);
                _tokensPerLine.Clear();
                _tokensPerLine.AddRange(tokensPerLine);
                _identifiers.Clear();
                foreach (var pair in identifiers)
                    _identifiers[pair.Key] = pair.Value;
                _materialize = null;
                return true;
            }
        }

        /// <summary>
        /// Lexes the current version if it is lazy. Repeats while a newer SetLazy arrived during the lex (its result was
        /// discarded), so the caller never sees the cleared lists of a still-lazy version. Lock order: _lazyGate -> lock(this)
        /// (see XSharpLineState); the materializer runs under _lazyGate only.
        /// </summary>
        private void EnsureTokens()
        {
            while (true)
            {
                var materialize = System.Threading.Volatile.Read(ref _materialize);
                if (materialize == null)
                    return;
                ITextSnapshot ss;
                lock (_lazyGate)
                {
                    lock (this)
                    {
                        // by reference: every SetLazy passes a new delegate of the same method, and delegate == compares by value
                        if (!ReferenceEquals(_materialize, materialize))
                            continue;   // another caller lexed it, or a newer version came: look again
                        ss = _snapShot;
                    }
                    // outside lock(this): the lex takes time, and SetLazy of a newer version must not wait for it
                    materialize(this, ss);
                    // the same SetLazy is still current although the run stored nothing (the materializer refused, e.g.
                    // its version was replaced by SetState without SetLazy): stop instead of lexing it again and again.
                    // Each other round of the loop needs a newer SetLazy, so the loop is bounded.
                    if (ReferenceEquals(System.Threading.Volatile.Read(ref _materialize), materialize))
                        return;
                }
            }
        }

        internal ITextSnapshotLine GetLine(int lineNo)
        {
            return _buffer.CurrentSnapshot.GetLineFromLineNumber(lineNo);
        }
        /// <summary>
        /// Returns token in the line, and when the line is continued also from the continued line
        /// </summary>
        /// <param name="lineNo">Starting Line Number</param>
        /// <returns>Tokens from the line and the lines following it when the statement is spread over multiple lines</returns>
        internal IList<IToken> GetTokensInLineAndFollowing(int lineNo)
        {
            _oldLex.Count(nameof(GetTokensInLineAndFollowing));
            var line = _buffer.CurrentSnapshot.GetLineFromLineNumber(lineNo);
            var result = TokensInSingleLine(line, true);
            lineNo += 1;
            while (HasLineState(lineNo, LineFlags.IsContinued))
            {
                line = _buffer.CurrentSnapshot.GetLineFromLineNumber(lineNo);
                var temp = TokensInSingleLine(line, true);
                result.AddRange(temp);
                lineNo += 1;
            }
            return result;
        }

        /// <summary>The tokens of one line (the oldlex count is made by the accessor that calls this).</summary>
        private List<IToken> TokensInSingleLine(ITextSnapshotLine line, bool allowCached)
        {
            List<IToken> tokens = new List<IToken>();
            if (line.Length == 0)
                return tokens;
            // A version whose tokens are not lexed yet (new path) lexes only this line
            if (line.Snapshot.Version == this.SnapShot.Version && allowCached && !IsLazy)
            {
                // When the snapshot matches, return a clone of the line we already have.
                // no need to lex again
                if (this._tokensPerLine.TryGetValue(line.LineNumber, out var token))
                    tokens.AddRange(token);
                return tokens;
            }
            tokens.AddRange(LexLineAlone(line.GetText(), line.Start.Position, line.LineNumber));
            return tokens;

        }

        /// <summary>
        /// The tokens of <paramref name="lineText"/> lexed alone with the old lexer, as the line <paramref name="line"/> (0 based)
        /// that starts at <paramref name="lineStart"/> (the lex-alone branch of the one-line accessor; the LineLexer of the old
        /// path and the fallback of the token seam).
        /// </summary>
        internal IList<IToken> LexLineAlone(string lineText, int lineStart, int line)
        {
            var tokens = new List<IToken>();
            tokens.AddRange(GetTokens(lineText));
            foreach (var token in tokens)
            {
                // Since this is the result of lexing a single line we have to adjust the indices
                // and the linenumber
                if (token is XSharpToken xt)
                {
                    xt.StartIndex += lineStart;
                    xt.StopIndex += lineStart;
                    xt.Line = line;
                }
            }
            return tokens;
        }

        /// <summary>
        /// Old path: the LexerTokenSource that BuildColorClassifications built for the current version (the same token
        /// objects as the per-line lists of SetTokens). Ignored when it is not the current version.
        /// </summary>
        internal void SetTokenSource(LexerTokenSource source)
        {
            lock (this)
            {
                if (source != null && _snapShot != null && source.Version == _snapShot.Version.VersionNumber)
                {
                    _tokenSource = source;
                    _tokenSourceSnapshot = _snapShot;
                }
            }
        }

        /// <summary>
        /// The token source of <paramref name="snapshot"/> (the buffer's current one for null): the classifier's
        /// (<see cref="XSharpClassifier.GetTokenSource"/>), without a classifier the old path's of this document. Never cached.
        /// </summary>
        internal IXsTokenSource GetTokenSource(ITextSnapshot snapshot = null)
        {
            if (snapshot == null)
                snapshot = _buffer.CurrentSnapshot;
            var classifier = _buffer.GetClassifier();
            if (classifier != null)
                return classifier.GetTokenSource(snapshot);
            return OldPathTokenSource(snapshot);
        }

        /// <summary>
        /// Old path: the version's LexerTokenSource (SetTokenSource) for its own snapshot: the same token objects as
        /// the one-line accessor; without a SetTokenSource the document's own (not lazy) version reads the per-line lists of
        /// SetTokens (LineListTokenSource); for any other snapshot every line lexed alone (LexLineAlone) as
        /// the old one-line accessor did. Continuation by the line states, nothing counted on the old path (on the new path,
        /// SetOldLexCounter, each line lexed alone and each per-line list read counts as oldlex).
        /// </summary>
        internal IXsTokenSource OldPathTokenSource(ITextSnapshot snapshot)
        {
            LexerTokenSource source;
            ITextSnapshot sourceSnapshot;
            lock (this)
            {
                source = _tokenSource;
                sourceSnapshot = _tokenSourceSnapshot;
            }
            Func<int, IList<IToken>> cachedLine = null;
            if (source == null)
            {
                sourceSnapshot = null;
                // The document's own version without a LexerTokenSource (SetTokens only, e.g. Find All
                // References' private documents) reads its per-line lists, as the one-line accessor did
                if (snapshot == SnapShot && !IsLazy)
                    cachedLine = line => CachedLine(snapshot, line);
            }
            // on the new path before the classifier installed a source (document open): every line the old lexer lexes alone
            // is a document-token read of the old lexer, counted as oldlex
            LineLexer lexer = LexLineAlone;
            if (_oldLex.IsSet)
                lexer = CountedLexLineAlone;
            return SnapshotTokenSource.OldPath(source, new SnapshotLines(snapshot, sourceSnapshot, false), cachedLine, lexer,
                line => HasLineState(line, LineFlags.IsContinued), e => Logger.Exception(e, "XDocument.OldPathTokenSource"));
        }

        /// <summary>
        /// A copy of the per-line list of <paramref name="line"/> (empty without one) while <paramref name="snapshot"/> is still the
        /// lexed current version; null otherwise (the line is lexed alone). On the new path a read counts as oldlex.
        /// </summary>
        private IList<IToken> CachedLine(ITextSnapshot snapshot, int line)
        {
            var tokens = new List<IToken>();
            lock (this)
            {
                if (_snapShot != snapshot || IsLazy)
                    return null;
                if (_tokensPerLine.TryGetValue(line, out var list))
                    tokens.AddRange(list);
            }
            // outside lock(this): the first count logs its caller
            _oldLex.Count(nameof(OldPathTokenSource));
            return tokens;
        }

        /// <summary>LexLineAlone counted as oldlex (OldPathTokenSource on the new path).</summary>
        private IList<IToken> CountedLexLineAlone(string lineText, int lineStart, int line)
        {
            _oldLex.Count(nameof(OldPathTokenSource));
            return LexLineAlone(lineText, lineStart, line);
        }

        /// <summary>
        /// <paramref name="counter"/> (TokenSeamCounters.CountOldLex of the classifier) counts every read of
        /// Tokens, TokensPerLine and GetTokensInLineAndFollowing and every line OldPathTokenSource lexes
        /// alone; the first counted read of the document logs its caller. Set by the classifier for a new-path version
        /// (PrepareTreeVersion), cleared by an old lex of a version (Clear) or with null. GetTokens(string) (snippets) is not
        /// counted. Never set with the option off.
        /// </summary>
        internal void SetOldLexCounter(Action counter)
        {
            _oldLex.Set(counter);
        }

        /// <summary>The frames that are not the caller of a document-token read: this document and the token seam.</summary>
        private static bool IsProbeFrame(System.Reflection.MethodBase method)
        {
            return OldLexProbe.IsDeclaredIn(method, typeof(XDocument))
                || OldLexProbe.IsDeclaredIn(method, typeof(OldLexProbe))
                || OldLexProbe.IsDeclaredIn(method, typeof(SnapshotTokenSource))
                || OldLexProbe.IsDeclaredIn(method, typeof(LexerTokenSource));
        }
        internal XSourceEntity GetCurrentEntity(IWpfTextView textView)
        {
            var point = textView.Caret.Position.BufferPosition;
            int currentLine = point.GetContainingLine().LineNumber;
            // LastOrDefault because we want the innermost entity
            // CLASS
            // METHOD
            // line        this line is both inside the class and the method. We want the method
            // END METHOD
            // END CLASS
            var currentEntity = _entities.LastOrDefault(e => e.Range.StartLine <= currentLine && e.Range.EndLine >= currentLine);
            return currentEntity;

        }
        internal IList<IToken> GetTokens(string text)
        {
            var tokens = new List<IToken>();
            try
            {
                string fileName;
                var file = _buffer.GetFile();
                if (file != null)
                {
                    fileName = file.FullPath;
                }
                else
                {
                    fileName = "MissingFile.prg";
                }
                bool ok = Parser.VsParser.Lex(text, fileName, (XSharpParseOptions) ParseOptions, this, out ITokenStream tokenStream, out var _);
                var stream = tokenStream as BufferedTokenStream;
                tokens.AddRange(stream.GetTokens());
                return tokens;
            }
            catch (Exception e)
            {
                Logger.Exception(e, "GetTokens");
            }
            return tokens;
        }
        private XParseOptions ParseOptions
        {
            get
            {
                var file = _buffer.GetFile();
                XParseOptions parseOptions ;
                if (file != null)
                {
                    parseOptions = file.Project.ParseOptions;
                }
                else
                {
                    parseOptions = XParseOptions.Default;
                }
                return parseOptions;
            }
        }

        #region IErrorListener
        public void ReportError(string fileName, LinePositionSpan span, string errorCode, string message, object[] args)
        {
            ; //  _errors.Add(new XError(fileName, span, errorCode, message, args));
        }

        public void ReportWarning(string fileName, LinePositionSpan span, string errorCode, string message, object[] args)
        {
            ; //  _errors.Add(new XError(fileName, span, errorCode, message, args));
        }
        #endregion



    }
}
