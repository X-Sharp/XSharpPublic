//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using Community.VisualStudio.Toolkit;
using Microsoft.VisualStudio.Editor;
using Microsoft.VisualStudio.Package;
using Microsoft.VisualStudio.Shell;
using Microsoft.VisualStudio.Text;
using Microsoft.VisualStudio.Text.Editor;
using Microsoft.VisualStudio.Text.Tagging;
using Microsoft.VisualStudio.TextManager.Interop;
using Microsoft.VisualStudio.Utilities;
using System;
using System.Collections.Generic;
using System.ComponentModel.Composition;
using XSharpModel;
#pragma warning disable CS0649 // Field is never assigned to, for the imported fields
namespace XSharp.LanguageService
{
    [Name(nameof(XSharpEditorCommandProvider))]
    [Export(typeof(IVsTextViewCreationListener))]
    [ContentType(Constants.LanguageName)]
    [TextViewRole(PredefinedTextViewRoles.Document)]
    [TextViewRole(PredefinedTextViewRoles.Editable)]

    internal class XSharpEditorCommandProvider : IVsTextViewCreationListener
    {

        [Import]
        internal IVsEditorAdaptersFactoryService EditorAdaptersFactoryService { get; set; }

        [Import]
        internal Microsoft.VisualStudio.Shell.SVsServiceProvider ServiceProvider { get; set; }

          // the default key is the VS2019 key.
        internal static object dropDownBarKey = typeof(IVsCodeWindow);

        internal static Dictionary<string, XSharpDropDownClient> _dropDowns = new Dictionary<string, XSharpDropDownClient>(StringComparer.OrdinalIgnoreCase);
        internal static Dictionary<string, List<IWpfTextView>> _textViews = new Dictionary<string, List<IWpfTextView>>(StringComparer.OrdinalIgnoreCase);

        private XSharpDropDownClient dropdown;

        public void VsTextViewCreated(IVsTextView textViewAdapter)
        {
            IWpfTextView textView = EditorAdaptersFactoryService.GetWpfTextView(textViewAdapter);
            if (textView == null)
                return;
            // a saved file is parsed again in the open documents that include it
            IncludeSaveReparse.EnsureStarted();
            // Create command handler for Formatting (case sync and indenting); not for a buffer without a document (Disable
            // Syntax Colorization ticked): it formats from the document's line states, and its constructor threw, which ended this
            // method before the drop-downs below
            if (textView.TextBuffer.GetDocument() != null)
            {
                textView.Properties.GetOrCreateSingletonProperty(() => new XSharpFormattingCommandHandler(textViewAdapter,
                                                                     textView));
            }
            IVsTextBuffer textBuffer = EditorAdaptersFactoryService.GetBufferAdapter(textView.TextBuffer);
            textView.TextBuffer.Properties.TryGetProperty(typeof(ITextDocument), out ITextDocument document);
            textViewAdapter.GetBuffer(out var textLines);
            if (textLines != null)
            {
                XFile file = null;
                string fileName = FilePathUtilities.GetFilePath(textLines);
                textLines.GetLanguageServiceID(out var langId);
                // Note that this may get called after the classifier has been instantiated

                if (langId == XSharpConstants.guidLanguageService)          // is our language service active ?
                {
                    // Get XFile and assign it to the TextBuffer
                    if (!textView.TextBuffer.Properties.TryGetProperty(typeof(XFile), out file))
                    {
                        file = XSolution.FindFile(fileName);

                        if (file == null)
                        {
                            XSolution.OrphanedFilesProject.AddFile(fileName);
                            file = XSolution.FindFile(fileName);
                        }

                    }
                    if (file != null)
                    {
                        var projects = XDatabase.GetProjectsPerFile(file);
                        if (projects.Count > 1)
                        {
                            ThreadHelper.JoinableTaskFactory.Run(async delegate
                            {
                                var project = await VS.Solutions.GetActiveProjectAsync();
                                if (project != null)
                                {
                                    var currentProject = XSolution.FindProjectByFileName(project.FullPath);
                                    if (currentProject != null)
                                    {
                                        if (file.Project.FileName != currentProject.FileName)
                                        {
                                            file.Project = currentProject;
                                        }
                                    }
                                }
                            });
                        }
                        file.Interactive = true;
                        textView.Properties.AddProperty(typeof(XFile), file);
                        // A keystroke replay for the keystroke timing, only when requested
                        KeystrokeReplay.StartIfRequested(textView.TextBuffer, file.FullPath);
                    }
                }
                // For VS 2017 we look for Microsoft.VisualStudio.Editor.Implementation.VsCodeWindowAdapter
                // For VS 2019 we look for Microsoft.VisualStudio.TextManager.Interop.IVsCodeWindow
                // Both implement IVsDropdownbarManager
                IVsDropdownBarManager dropDownBarManager = null;
                if (dropDownBarKey != null && textView.Properties.ContainsProperty(dropDownBarKey))
                {
                    object window = textView.Properties.GetProperty(dropDownBarKey);
                    dropDownBarManager = window as IVsDropdownBarManager;
                }
                if (dropDownBarManager == null)
                {
                    // look at all the properties to find the one that implements IVsDropdownBarManager
                    foreach (var property in textView.Properties.PropertyList)
                    {
                        if (property.Value is IVsDropdownBarManager manager)
                        {
                            dropDownBarKey = property.Key;  // remember key for next iteration
                            dropDownBarManager = manager;
                            break;
                        }
                    }
                }
                // The same file may be open in multiple textViews
                // these will share the same dropdown
                if (_dropDowns.ContainsKey(fileName))
                {
                    dropdown = _dropDowns[fileName];
                    dropdown.addTextView(textView, textViewAdapter);
                }
                else if (dropDownBarManager != null)
                {
                    dropdown = new XSharpDropDownClient(dropDownBarManager, file);
                    dropDownBarManager.RemoveDropdownBar();
                    dropDownBarManager.AddDropdownBar(3, dropdown);
                    _dropDowns.Add(fileName, dropdown);
                    dropdown.addTextView(textView, textViewAdapter);
                }
                if (!_textViews.ContainsKey(fileName))
                {
                    _textViews.Add(fileName, new List<IWpfTextView>());
                }
                _textViews[fileName].Add(textView);
                textView.Closed += TextView_Closed;
            }

        }

        private void TextView_Closed(object sender, EventArgs e)
        {
            // It is possible that the same file is open in 2 windows (split window)
            // These will share the same dropdown.
            // That is why when closing a textView we need to check to see if there are still textViews left
            // for the same file.
            if (sender is IWpfTextView textView)
            {
                textView.Closed -= TextView_Closed;
                if (textView.Properties.TryGetProperty<XFile>(typeof(XFile), out var xFile))
                {
                    var fileName = xFile.FullPath;
                    if (_textViews.TryGetValue(fileName, out var list))
                    {
                        if (list.Contains(textView))
                        {
                            list.Remove(textView);
                        }
                        if (list.Count == 0)
                        {
                            _textViews.Remove(fileName);
                            _dropDowns.Remove(fileName);
                        }
                    }
                }
            }
        }
    }
}

