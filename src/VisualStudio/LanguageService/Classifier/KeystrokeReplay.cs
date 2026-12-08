//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using Microsoft.VisualStudio.Shell;
using Microsoft.VisualStudio.Text;
using System;
using System.Collections.Generic;
using System.Globalization;
using System.IO;
using System.Threading.Tasks;
using XSharp.Settings;
using XSharp.Support;
using Task = System.Threading.Tasks.Task;

namespace XSharp.LanguageService
{
    /// <summary>
    /// The keystroke replay of the measurement: when the parse log is on
    /// and the environment variable XSHARP_REPLAY_EDITS names a keystroke-edits.tsv of the bench (XSharp.Syntax.Bench
    /// --write-keystroke-docs) whose "doc" line is the opened document, the document gets the insert-undo chain of that list:
    /// each insert and its undo applied to the buffer, each waiting until the classifier has parsed its version. Every edit is
    /// logged ("XSharpClassifier.Replay edit=n kind=insert|undo|warmup v=version"); the parse lines carry the times
    /// (XSharpClassifier.ParseAsync). Nothing happens without the variable.
    /// </summary>
    internal static class KeystrokeReplay
    {
        public const string Variable = "XSHARP_REPLAY_EDITS";
        private static bool s_started;

        public static void StartIfRequested(ITextBuffer buffer, string documentPath)
        {
            var list = Environment.GetEnvironmentVariable(Variable);
            if (s_started || !XSettings.EnableParseLog || string.IsNullOrEmpty(list) || !File.Exists(list) || string.IsNullOrEmpty(documentPath))
            {
                return;
            }
            var edits = EditsFor(list, documentPath, out var length);
            if (edits == null)
            {
                return;
            }
            s_started = true;
            if (buffer.CurrentSnapshot.Length != length)
            {
                Logger.Information("XSharpClassifier.Replay stopped: the document does not have the length of the edit list");
                return;
            }
            _ = ThreadHelper.JoinableTaskFactory.RunAsync(() => RunAsync(buffer, edits));
        }

        /// <summary>The edits of the list's document whose path is <paramref name="documentPath"/> (warm-up first), or null.</summary>
        private static List<(bool Timed, int Position, string Text)> EditsFor(string list, string documentPath, out int length)
        {
            length = -1;
            int doc = -1, index = 0;
            var edits = new List<(bool, int, string)>();
            foreach (var line in File.ReadAllLines(list))
            {
                var parts = line.Split('\t');
                if (parts[0] == "doc")
                {
                    if (string.Equals(Path.GetFullPath(parts[2]), Path.GetFullPath(documentPath), StringComparison.OrdinalIgnoreCase))
                    {
                        doc = index;
                        length = int.Parse(parts[4], CultureInfo.InvariantCulture);
                    }
                    index++;
                }
                else if (parts.Length >= 4 && doc >= 0 && int.Parse(parts[1], CultureInfo.InvariantCulture) == doc)
                {
                    edits.Add((parts[0] == "E", int.Parse(parts[2], CultureInfo.InvariantCulture), parts[3]));
                }
            }
            return doc < 0 ? null : edits;
        }

        private static async Task RunAsync(ITextBuffer buffer, List<(bool Timed, int Position, string Text)> edits)
        {
            await ThreadHelper.JoinableTaskFactory.SwitchToMainThreadAsync();
            XSharpClassifier classifier = null;
            for (int wait = 0; wait < 300 && classifier == null; wait++)
            {
                if (!buffer.Properties.TryGetProperty(typeof(XSharpClassifier), out classifier))
                {
                    await Task.Delay(100);
                    await ThreadHelper.JoinableTaskFactory.SwitchToMainThreadAsync();
                }
            }
            if (classifier == null)
            {
                Logger.Information("XSharpClassifier.Replay stopped: no classifier for the buffer");
                return;
            }
            int n = 0;
            foreach (var (timed, position, text) in edits)
            {
                // the guards of the bench's chained child: a position beyond the text goes to its end, one between CR and LF before the CR
                var snapshot = buffer.CurrentSnapshot;
                int at = Math.Min(position, snapshot.Length);
                if (at > 0 && at < snapshot.Length && snapshot[at - 1] == '\r' && snapshot[at] == '\n')
                {
                    at--;
                }
                await ApplyAndWaitAsync(buffer, classifier, at, 0, text, timed ? "insert" : "warmup", n++);
                await ApplyAndWaitAsync(buffer, classifier, at, text.Length, "", timed ? "undo" : "warmup", n++);
            }
            Logger.Information("XSharpClassifier.Replay done edits=" + n.ToString(CultureInfo.InvariantCulture));
        }

        private static async Task ApplyAndWaitAsync(ITextBuffer buffer, XSharpClassifier classifier, int position, int length, string text, string kind, int n)
        {
            await ThreadHelper.JoinableTaskFactory.SwitchToMainThreadAsync();
            var parsed = new TaskCompletionSource<bool>(TaskCreationOptions.RunContinuationsAsynchronously);
            int target = int.MaxValue;
            EventHandler<ITextSnapshot> handler = (sender, snapshot) =>
            {
                if (snapshot.Version.VersionNumber >= target)
                {
                    parsed.TrySetResult(true);
                }
            };
            classifier.ParseCompleted += handler;
            try
            {
                ITextSnapshot after;
                using (var edit = buffer.CreateEdit())
                {
                    edit.Replace(new Span(position, length), text);
                    after = edit.Apply();
                }
                target = after.Version.VersionNumber;
                Logger.Information(FormattableString.Invariant($"XSharpClassifier.Replay edit={n} kind={kind} v={target}"));
                if (await Task.WhenAny(parsed.Task, Task.Delay(30000)) != parsed.Task)
                {
                    Logger.Information(FormattableString.Invariant($"XSharpClassifier.Replay timeout edit={n} v={target}"));
                }
            }
            finally
            {
                classifier.ParseCompleted -= handler;
            }
        }
    }
}
