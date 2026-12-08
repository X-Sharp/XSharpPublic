//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//


using Community.VisualStudio.Toolkit;

using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;

using Microsoft.VisualStudio.Text;

using Task = System.Threading.Tasks.Task;

namespace XSharp.LanguageService.Commands
{
    internal class CommentCommand : AbstractCommand
    {

        readonly static string[] CommentChars = new[] { "//", "&&", "*" };

        public static async Task InitializeAsync()
        {
            var cmdToggleBlock = await VS.Commands.FindCommandAsync("Edit.ToggleBlockComment");
            var cmdToggleLine = await VS.Commands.FindCommandAsync("Edit.ToggleLineComment");
            var cmdCommentSelection = await VS.Commands.FindCommandAsync("Edit.CommentSelection");
            var cmdUnCommentSelection = await VS.Commands.FindCommandAsync("Edit.UncommentSelection");

            // We need to manually intercept the commenting command, because language services swallow these commands.
            if (cmdCommentSelection != null)
                await VS.Commands.InterceptAsync(cmdCommentSelection, () => Execute(CommentSelection));
            if (cmdUnCommentSelection != null)
                await VS.Commands.InterceptAsync(cmdUnCommentSelection, () => Execute(UncommentSelection));
            if (cmdToggleBlock != null)
                await VS.Commands.InterceptAsync(cmdToggleBlock, () => Execute(ToggleBlockComment));
            if (cmdToggleLine != null)
                await VS.Commands.InterceptAsync(cmdToggleLine, () => Execute(ToggleLineComment));
        }

        private static (int, int) SortLowHigh(int start, int end)
        {
            if (start > end)
            {
                return (end, start);
            }
            return (start, end);
        }


        private static void UnCommentBlock(DocumentView doc, ITextEdit editsession, IToken token)
        {
            var text = token.Text;
            if (text.StartsWith("/*") && text.EndsWith("*/"))
            {
                text = text.Substring(2, text.Length - 4);
                editsession.Replace(token.StartIndex, token.Text.Length, text);
            }
        }
        private static void CommentBlock(DocumentView doc, ITextEdit editsession, SnapshotSpan selection)
        {
            var text = selection.GetText();
            text = "/*" + text + "*/";
            editsession.Replace(selection, text);
        }
        private static void CommentLine(DocumentView doc, ITextEdit editsession, SnapshotSpan selection)
        {
            var text = selection.GetText();
            var trimmed = text.TrimStart();
            var prefix = text.Substring(0, text.Length - trimmed.Length);
            var newtext = prefix + "// " + trimmed;
            editsession.Replace(selection, newtext);
        }
        private static void UnCommentLine(DocumentView doc, ITextEdit editsession, SnapshotSpan selection)
        {
            var text = selection.GetText();
            var trimmed = text.TrimStart();
            var prefix = text.Substring(0, text.Length - trimmed.Length);
            if (trimmed.StartsWith("//"))
            {
                text = prefix + trimmed.Substring(2).TrimStart();
                editsession.Replace(selection, text);
            }

        }

        private static void ToggleBlockComment(DocumentView doc)
        {
            var snapshot = doc.TextBuffer.CurrentSnapshot;
            var sel = doc.TextView.Selection;
            using (var editsession = doc.TextBuffer.CreateEdit())
            {
                foreach (var selection in sel.SelectedSpans)
                {
                    var (start, end) = SortLowHigh(selection.Start.Position, selection.End.Position);
                    if (SameLine(snapshot, start, end) && UnCommentInlineBlock(snapshot, editsession, start))
                    {
                        // the pair on the line itself
                    }
                    else if (OnMultiLineComment(doc, snapshot, start, out var token))
                    {
                        UnCommentBlock(doc, editsession, token);
                    }
                    else
                    {
                        CommentBlock(doc, editsession, selection);
                    }
                }
                editsession.Apply();
            }

        }

        /// <summary>
        /// The /* */ pair on <paramref name="lineText"/> around <paramref name="column"/> (from its /* through its */): the
        /// last "/*" at or before the column and the first "*/" behind it on the same line, when the column is not behind that "*/";
        /// null when there is none. Inside a multi-line block comment Comment adds such a pair, and the lexer ends the outer block
        /// at its "*/", so the outer comment token is not the one to remove.
        /// </summary>
        internal static (int Open, int Close)? InlineBlockComment(string lineText, int column)
        {
            if (string.IsNullOrEmpty(lineText))
                return null;
            int from = System.Math.Min(System.Math.Max(column, 0) + 1, lineText.Length - 1);
            int open = lineText.LastIndexOf("/*", from, System.StringComparison.Ordinal);
            if (open < 0)
                return null;
            int close = lineText.IndexOf("*/", open + 2, System.StringComparison.Ordinal);
            if (close < 0 || column > close + 2)
                return null;
            return (open, close);
        }

        /// <summary>The selection starts and ends on one line (the inline pair applies only there; a multi-line selection keeps its
        /// line or block handling).</summary>
        private static bool SameLine(ITextSnapshot snapshot, int start, int end)
            => snapshot.GetLineNumberFromPosition(start) == snapshot.GetLineNumberFromPosition(end);

        /// <summary>Removes the /* */ pair of the line around <paramref name="start"/>; false when the line has none.</summary>
        private static bool UnCommentInlineBlock(ITextSnapshot snapshot, ITextEdit editsession, int start)
        {
            var line = snapshot.GetLineFromPosition(start);
            var pair = InlineBlockComment(line.GetText(), start - line.Start.Position);
            if (pair == null)
                return false;
            // both edits are positions of the snapshot the edit was created on
            editsession.Delete(line.Start.Position + pair.Value.Close, 2);
            editsession.Delete(line.Start.Position + pair.Value.Open, 2);
            return true;
        }

        private static bool OnMultiLineComment(DocumentView doc, ITextSnapshot snapshot, int start, out IToken token)
        {
            var xdoc = doc.TextBuffer.GetDocument();
            var line = snapshot.GetLineFromPosition(start);
            // the tokens of the snapshot's lines from its token source, fetched per call
            var source = doc.TextBuffer.GetTokenSource(snapshot);
            token = LineTokenConsumers.MultiLineCommentStart(source, line.LineNumber,
                l => xdoc.LineState.Get(l, out var state) && state.HasFlag(LineFlags.MultiLineComments));
            return token != null;
        }

        private static void ToggleLineComment(DocumentView doc)
        {
            var snapshot = doc.TextBuffer.CurrentSnapshot;
            var sel = doc.TextView.Selection;
            var act = sel.ActivePoint;
            var anch = sel.AnchorPoint;
            var caretPos = sel.ActivePoint.Position;
            using (var editsession = doc.TextBuffer.CreateEdit())
            {
                foreach (var selection in sel.SelectedSpans)
                {
                    bool done = false;
                    var (start, end) = SortLowHigh(selection.Start.Position, selection.End.Position);
                    var line = snapshot.GetLineFromPosition(start);
                    var text = line.GetText();
                    bool uncomment = text.TrimStart().StartsWith("//");
                    do
                    {
                        line = snapshot.GetLineFromPosition(start);
                        var span = line.Extent;
                        if (uncomment)
                        {
                            UnCommentLine(doc, editsession, span);
                        }
                        else
                        {
                            CommentLine(doc, editsession, span);
                        }
                        start = line.EndIncludingLineBreak.Position;
                    } while (!done && start < end);
                }
                editsession.Apply();
            }
            snapshot = doc.TextBuffer.CurrentSnapshot;
            if (anch < act)
            {
                anch = anch.TranslateTo(snapshot, PointTrackingMode.Negative);
                act = act.TranslateTo(snapshot);
                caretPos = caretPos.TranslateTo(snapshot, PointTrackingMode.Positive);
            }
            else
            {
                anch = anch.TranslateTo(snapshot);
                caretPos = caretPos.TranslateTo(snapshot, PointTrackingMode.Negative);
                act = act.TranslateTo(snapshot, PointTrackingMode.Negative);
            }
            doc.TextView.Selection.Select(anch, act);
            doc.TextView.Caret.MoveTo(caretPos);



        }

        private static void CommentSelection(DocumentView doc)
        {
            // Todo: add check to see if we have a block marked on a single line
            // in that case surround with /* */
            var snapshot = doc.TextBuffer.CurrentSnapshot;
            var sel = doc.TextView.Selection;
            using (var editsession = doc.TextBuffer.CreateEdit())
            {
                foreach (var selection in sel.SelectedSpans)
                {
                    var (start, end) = SortLowHigh(selection.Start.Position, selection.End.Position);
                    bool singleLine = start != end && selection.Start.GetContainingLine().LineNumber == selection.End.GetContainingLine().LineNumber;
                    if (singleLine)
                    {
                        CommentBlock(doc, editsession, selection);
                    }
                    else
                    {
                        // selection may have multiple lines
                        do
                        {
                            var line = snapshot.GetLineFromPosition(start);
                            CommentLine(doc, editsession, line.Extent);
                            start = line.EndIncludingLineBreak.Position;
                        } while (start < end);
                    }
                }
                editsession.Apply();
            }
        }
        private static void UncommentSelection(DocumentView doc)
        {
            var snapshot = doc.TextBuffer.CurrentSnapshot;
            var sel = doc.TextView.Selection;
            using (var editsession = doc.TextBuffer.CreateEdit())
            {
                foreach (var selection in sel.SelectedSpans)
                {
                    var (start, end) = SortLowHigh(selection.Start.Position, selection.End.Position);
                    if (SameLine(snapshot, start, end) && UnCommentInlineBlock(snapshot, editsession, start))
                    {
                        // the pair on the line itself (also inside a multi-line block comment)
                    }
                    else if (OnMultiLineComment(doc, snapshot, start, out var token))
                    {
                        UnCommentBlock(doc, editsession, token);
                    }
                    else
                    {
                        // selection may have multiple lines
                        do
                        {
                            var line = snapshot.GetLineFromPosition(start);
                            UnCommentLine(doc, editsession, line.Extent);
                            start = line.EndIncludingLineBreak.Position;
                            if (start == end)
                                break;
                        } while (start <= end);

                    }
                }
                editsession.Apply();
            }
        }
    }

}

