//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using Microsoft.VisualStudio.Text;
using System;
using System.Collections.Generic;
using System.Linq;
using XSharp.Syntax.Ide;

namespace XSharp.LanguageService
{
    /// <summary>
    /// The new parser's document of one editor buffer: the XsIdeDocument and the snapshot its
    /// tree belongs to. <see cref="UpdateTo"/> brings it to a later snapshot with the changes of the versions in between, or
    /// parses in full when there is no document, the snapshot is not on the buffer's version chain, or the last update failed.
    /// A failure is counted (<see cref="Failures"/>); the next update parses in full. Not thread-safe: the classifier serializes it.
    /// </summary>
    internal sealed class IdeDocumentState
    {
        private XsIdeDocument _document;
        private ITextSnapshot _snapshot;
        private int _failures;

        /// <param name="optionsKey">The project and parse options this document parses with.</param>
        public IdeDocumentState(ParseOptionsKey optionsKey)
        {
            OptionsKey = optionsKey;
        }

        /// <summary>
        /// The project and parse options the document parses with: the XsIdeDocument keeps the options it was created
        /// with, so the classifier replaces this state when the key of a parse is not the same.
        /// </summary>
        public ParseOptionsKey OptionsKey { get; }

        /// <summary>The snapshot the document's tree belongs to (the base of the next incremental update); null without one.</summary>
        public ITextSnapshot Snapshot => _snapshot;

        /// <summary>
        /// The updates that failed in a row (0 after a successful one), for the log only: no old-lexer fallback, the
        /// buffer never stays on XsParser; every update after a failure parses the whole text again.
        /// </summary>
        public int Failures => _failures;

        /// <summary>
        /// The snapshot whose model was handed to the code model (or whose parse failed): a second parse of the same
        /// snapshot has nothing to do.
        /// </summary>
        public ITextSnapshot HandedOver { get; private set; }

        /// <summary>Records that <paramref name="snapshot"/> was handed over.</summary>
        public void MarkHandedOver(ITextSnapshot snapshot)
        {
            HandedOver = snapshot;
        }

        /// <summary>
        /// The next <see cref="UpdateTo"/> parses the whole text, also of the snapshot handed over last (the
        /// document, its snapshot and <see cref="HandedOver"/> are cleared): after the background build of UDC rules that a
        /// cached-only parse (the UI thread) left pending.
        /// </summary>
        public void ForceFullParse()
        {
            _document = null;
            _snapshot = null;
            HandedOver = null;
        }

        /// <summary>Why the last <see cref="UpdateTo"/> failed (the exception or IdeFile.Crash), for the fallback log entry.</summary>
        public string LastFailure { get; private set; }

        /// <summary>
        /// The model of <paramref name="target"/>, or null when the new parser failed (the caller installs the lexer-only colors
        /// and keeps the last model).
        /// <paramref name="fullParse"/> parses a whole text (SourceWalker.NewDocument).
        /// </summary>
        public IdeParseResult UpdateTo(ITextSnapshot target, Func<string, XsIdeDocument> fullParse)
        {
            IdeParseResult result;
            try
            {
                var changes = _document != null ? ChangesTo(target) : null;
                if (changes == null)
                {
                    _document = fullParse(target.GetText());
                    result = _document.Current;
                }
                else
                {
                    result = changes.Count == 0 ? _document.Current : _document.Update(changes);
                }
            }
            catch (Exception e)
            {
                result = null;
                LastFailure = e.ToString();
            }
            if (result == null || !string.IsNullOrEmpty(result.File.Crash))
            {
                if (result != null)
                {
                    LastFailure = result.File.Crash;
                }
                _document = null;
                _snapshot = null;
                _failures++;
                return null;
            }
            _failures = 0;
            _snapshot = target;
            return result;
        }

        /// <summary>
        /// The changes from the document's snapshot to <paramref name="target"/> in sequential form, or null when they cannot be
        /// followed (another buffer, an older target, a version without its changes).
        /// </summary>
        private List<IdeTextChange> ChangesTo(ITextSnapshot target)
        {
            if (_snapshot == null || _snapshot.TextBuffer != target.TextBuffer ||
                _snapshot.Version.VersionNumber > target.Version.VersionNumber)
            {
                return null;
            }
            var changes = new List<IdeTextChange>();
            for (var version = _snapshot.Version; version.VersionNumber < target.Version.VersionNumber; version = version.Next)
            {
                if (version.Next == null || version.Changes == null)
                {
                    return null;
                }
                changes.AddRange(IdeTextChange.FromNormalized(version.Changes.Select(c => (c.OldPosition, c.OldLength, c.NewText)).ToList()));
            }
            return changes;
        }
    }
}
