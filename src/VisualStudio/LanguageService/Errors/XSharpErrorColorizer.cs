#if !NOTUSED
//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.ComponentModel.Composition;
using System.Linq;
using Microsoft.VisualStudio.Text;
using Microsoft.VisualStudio.Text.Classification;
using Microsoft.VisualStudio.Text.Adornments;
using Microsoft.VisualStudio.Text.Tagging;
using Microsoft.VisualStudio.Utilities;
using XSharp.Support;
using XSharpModel;
using LanguageService.SyntaxTree;

namespace XSharp.LanguageService
{
    [Export(typeof(ITaggerProvider))]
    [TagType(typeof(IErrorTag))]
    [ContentType(XSharpConstants.LanguageName)]
    internal sealed class XSharpErrorTaggerProvider : ITaggerProvider
    {
        [Import]
        private ITextDocumentFactoryService factory = null;

        public ITagger<T> CreateTagger<T>(ITextBuffer buffer) where T : ITag
        {
            if (!factory.IsXSharpDocument(buffer))
            {
                return null;
            }

            return buffer.Properties.GetOrCreateSingletonProperty<ITagger<T>>(
                () => new XSharpErrorTagger(buffer) as ITagger<T>);
        }
    }

    internal sealed class XSharpErrorTagger : ITagger<IErrorTag>
    {
        private readonly ITextBuffer _buffer;
        private readonly IErrorTag _errorTag;
        private XFile _file;
        private XSharpClassifier _classifier;

        public event EventHandler<SnapshotSpanEventArgs> TagsChanged;

        public XSharpErrorTagger(ITextBuffer buffer)
        {
            _buffer = buffer;
            _file = buffer.GetFile();
            _errorTag = new ErrorTag(PredefinedErrorTypeNames.SyntaxError);
            _buffer.Changed += BufferChanged;

            _classifier = buffer.GetClassifier();
            if (_classifier != null)
            {
                _classifier.ClassificationChanged += ClassifierChanged;
            }
        }

        private void BufferChanged(object sender, TextContentChangedEventArgs e)
        {
            if (_classifier == null)
            {
                _classifier = _buffer.GetClassifier();
                if (_classifier != null)
                {
                    _classifier.ClassificationChanged += ClassifierChanged;
                }
            }

            RaiseTagsChanged(_buffer.CurrentSnapshot);
        }

        private void ClassifierChanged(object sender, ClassificationChangedEventArgs e)
        {
            RaiseTagsChanged(_buffer.CurrentSnapshot);
        }

        private void RaiseTagsChanged(ITextSnapshot snapshot)
        {
            if (snapshot == null)
            {
                return;
            }

            TagsChanged?.Invoke(this, new SnapshotSpanEventArgs(new SnapshotSpan(snapshot, 0, snapshot.Length)));
        }

        public IEnumerable<ITagSpan<IErrorTag>> GetTags(NormalizedSnapshotSpanCollection spans)
        {
            if (spans.Count == 0)
            {
                yield break;
            }

            // The broken directive lines of the new parser's tree, besides the project's intellisense errors
            foreach (var directiveTag in DirectiveTags(spans))
            {
                yield return directiveTag;
            }

            _file = _file ?? _buffer.GetFile();
            if (_file?.Project?.ProjectNode == null)
            {
                yield break;
            }

            List<IXErrorPosition> errors = _file.Project.ProjectNode.GetIntellisenseErrors(_file.FullPath);
            if (errors == null || errors.Count == 0)
            {
                yield break;
            }

            var snapshot = spans[0].Snapshot;
            foreach (var error in errors)
            {
                if (!TryCreateErrorSpan(snapshot, error, out var errorSpan))
                {
                    continue;
                }

                if (spans.Any(requestedSpan => requestedSpan.IntersectsWith(errorSpan)))
                {
                    yield return new TagSpan<IErrorTag>(errorSpan, _errorTag);
                }
            }
        }

        /// <summary>
        /// The error tags of the broken directive lines of the classifier's installed tree (new parser path
        /// only; the old path and a lexer-only version have none), each with the diagnostic message as its tooltip. The tree belongs
        /// to its own snapshot: the spans are translated to the requested one (EdgeExclusive) and skipped when that cannot be done.
        /// Never throws: a failure here must not take the project's error tags down.
        /// </summary>
        private IList<ITagSpan<IErrorTag>> DirectiveTags(NormalizedSnapshotSpanCollection spans)
        {
            var result = new List<ITagSpan<IErrorTag>>();
            try
            {
                var classifier = _classifier ?? _buffer.GetClassifier();
                if (classifier == null)
                {
                    return result;
                }

                var tags = classifier.GetDirectiveTags(out var treeSnapshot);
                if (treeSnapshot == null || tags.Count == 0)
                {
                    return result;
                }

                var snapshot = spans[0].Snapshot;
                foreach (var tag in tags)
                {
                    if (!TryTranslate(treeSnapshot, tag.Start, tag.Length, snapshot, out var span))
                    {
                        continue;
                    }

                    if (spans.Any(requestedSpan => requestedSpan.IntersectsWith(span)))
                    {
                        result.Add(new TagSpan<IErrorTag>(span, new ErrorTag(PredefinedErrorTypeNames.SyntaxError, tag.Message)));
                    }
                }
            }
            catch (Exception e)
            {
                Logger.Exception(e, "XSharpErrorTagger.DirectiveTags");
            }

            return result;
        }

        private static bool TryTranslate(ITextSnapshot treeSnapshot, int start, int length, ITextSnapshot snapshot, out SnapshotSpan span)
        {
            span = default;
            if (treeSnapshot.TextBuffer != snapshot.TextBuffer || start < 0 || length <= 0 || start + length > treeSnapshot.Length)
            {
                return false;
            }

            var treeSpan = new SnapshotSpan(treeSnapshot, start, length);
            span = treeSnapshot.Version.VersionNumber == snapshot.Version.VersionNumber
                ? treeSpan
                : treeSpan.TranslateTo(snapshot, SpanTrackingMode.EdgeExclusive);
            return span.Length > 0;
        }

        private static bool TryCreateErrorSpan(ITextSnapshot snapshot, IXErrorPosition error, out SnapshotSpan span)
        {
            span = default;
            if (snapshot == null || error == null || snapshot.LineCount == 0)
            {
                return false;
            }

            int lineNumber = Math.Max((int)error.Line - 1, 0);
            if (lineNumber >= snapshot.LineCount)
            {
                return false;
            }
            var line = snapshot.GetLineFromLineNumber(lineNumber);
            if (line.Length == 0)
            {
                return false;
            }
            int start = line.Start.Position + Math.Max((int)error.Column - 1, 0);
            if (start >= line.End.Position)
            {
                start = line.End.Position - 1;
            }

            // the line's tokens from the buffer's token source (no old one-line lex; both paths have one)
            var tokens = snapshot.TextBuffer.GetTokenSource(snapshot)?.LineTokens(lineNumber, false);

            // find token for line & column number
            IToken token = null;
            if ( tokens != null)
            {
                foreach (var t in tokens)
                {
                    if (t.Line == lineNumber + 1 && t.StartIndex <= start && start < t.StopIndex)
                    {
                        token = t;
                        break;
                    }
                }
            }

            int length = Math.Max((int)error.Length, 1);
            if (token != null)
                length = token.Text.Length;
            int end = Math.Min(start + length, line.End.Position);
            if (end <= start)
            {
                end = Math.Min(start + 1, line.End.Position);
                if (end <= start)
                {
                    return false;
                }
            }

            span = new SnapshotSpan(snapshot, Span.FromBounds(start, end));
            return true;
        }
    }
}
#endif
