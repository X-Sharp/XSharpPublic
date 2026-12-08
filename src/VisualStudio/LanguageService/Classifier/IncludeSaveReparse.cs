//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using Community.VisualStudio.Toolkit;
using Microsoft.VisualStudio.Shell;
using XSharp.Support;
using XSharpModel;

namespace XSharp.LanguageService
{
    /// <summary>
    /// When a file is saved, the open X# documents that include it are parsed again in full, so their excluded code,
    /// their UDC words and the squiggles that come from the include follow the saved header without an edit of the includer. The
    /// include list is the code model's (XFile.IncludeFiles, both paths). The reparse waits <see cref="DelayMs"/>: the IDE's UDC rule
    /// sets check their include files at most every 2 s (XsUdcRuleSets.CheckIntervalMs).
    /// </summary>
    internal static class IncludeSaveReparse
    {
        /// <summary>The wait between the save and the reparse (the rule sets' include check interval and a margin).</summary>
        internal const int DelayMs = 2300;

        private static bool _started;

        /// <summary>Subscribes to the document saves once (UI thread).</summary>
        internal static void EnsureStarted()
        {
            ThreadHelper.ThrowIfNotOnUIThread();
            if (_started)
                return;
            _started = true;
            VS.Events.DocumentEvents.Saved += OnSaved;
        }

        /// <summary>
        /// <paramref name="includes"/> (file names as the preprocessor resolved them) names <paramref name="savedPath"/>, comparing
        /// full paths and ignoring case; names that are no valid path are skipped.
        /// </summary>
        internal static bool Includes(IEnumerable<string> includes, string savedPath)
        {
            if (includes == null || string.IsNullOrEmpty(savedPath))
                return false;
            string saved;
            try
            {
                saved = Path.GetFullPath(savedPath);
            }
            catch (Exception)
            {
                return false;
            }
            foreach (var include in includes)
            {
                if (string.IsNullOrEmpty(include))
                    continue;
                try
                {
                    if (string.Equals(Path.GetFullPath(include), saved, StringComparison.OrdinalIgnoreCase))
                        return true;
                }
                catch (Exception)
                {
                    // an include name that is no path (an embedded header) names no saved file
                }
            }
            return false;
        }

        private static void OnSaved(string path)
        {
            ThreadHelper.ThrowIfNotOnUIThread();
            try
            {
                var classifiers = new List<XSharpClassifier>();
                foreach (var views in XSharpEditorCommandProvider._textViews.Values)
                {
                    var buffer = views.FirstOrDefault()?.TextBuffer;
                    var file = buffer?.GetFile();
                    var classifier = buffer?.GetClassifier();
                    if (file == null || classifier == null || string.Equals(file.FullPath, path, StringComparison.OrdinalIgnoreCase))
                        continue;
                    var includes = file.IncludeFiles?.ToArray().Select(i => i?.FileName);
                    if (Includes(includes, path) && !classifiers.Contains(classifier))
                        classifiers.Add(classifier);
                }
                if (classifiers.Count == 0)
                    return;
                Logger.Information($"IncludeSaveReparse: {path} saved, {classifiers.Count} open includer(s) parsed again in {DelayMs} ms");
#pragma warning disable VSSDK007 // fire and forget: the reparse runs on its own; the package's factory tracks it
                ThreadHelper.JoinableTaskFactory.RunAsync(async () =>
                {
                    await System.Threading.Tasks.Task.Delay(DelayMs);
                    foreach (var classifier in classifiers)
                    {
                        await classifier.ReparseAfterIncludeSavedAsync();
                    }
                });
#pragma warning restore VSSDK007
            }
            catch (Exception e)
            {
                Logger.Exception(e, "IncludeSaveReparse.OnSaved");
            }
        }
    }
}
