//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using Community.VisualStudio.Toolkit;
using Microsoft.VisualStudio.Shell;
using Microsoft.VisualStudio.Shell.Interop;
using Microsoft.VisualStudio.Text.Editor;
using System;
using System.IO;
using XSharpModel;
using File = System.IO.File;
using XSharp.Settings;
using XSharp.Support;
using System.Collections;
using System.Collections.Generic;
using XSharp.LanguageService.FindReferences;
using XSharp.LanguageService.ForeignSource;
using LanguageService.SyntaxTree;
namespace XSharp.LanguageService
{
    class XSharpGotoDefinition
    {

        internal static void Goto(IXSymbol element, ITextView TextView, CompletionState state)
        {
            //if (element is IXTypeSymbol xtype)
            //{
            //    // when the cursor is before a "{" then goto the constructor and not the type
            //    var ctors = xtype.GetConstructors();
            //    if (ctors.Length > 0)
            //    {
            //        element = ctors[0];
            //    }
            //}

            if (element is XSourceEntity source)
            {
                source.OpenEditor();
            }
            else if (element is XPETypeSymbol petype)
            {
                if (!GotoForeignSource(petype, petype))
                    GotoSystemType(TextView, petype, petype);
            }
            else if (element is XPEMemberSymbol pemember)
            {
                var petype2 = pemember.Parent as XPETypeSymbol;
                if (!GotoForeignSource(petype2, pemember))
                    GotoSystemType(TextView, petype2, pemember);
            }
            else
            {
                VS.MessageBox.Show("Cannot navigate to the symbol under the cursor", "",
                    icon: OLEMSGICON.OLEMSGICON_INFO,
                    buttons: OLEMSGBUTTON.OLEMSGBUTTON_OK);
            }
        }
        /// <summary>
        /// A DLL symbol from a C# or VB project of the solution: open its source. False when it is not one, or its
        /// source cannot be found; the caller then shows the generated header.
        /// </summary>
        private static bool GotoForeignSource(XPETypeSymbol petype, XPESymbol element)
        {
            var found = ForeignNavigator.Find(petype, element);
            if (found.Count == 0)
                return false;
            if (found.Count == 1)
                ForeignNavigator.Open(found[0]);
            else
                ForeignNavigator.Present(found, element, $"'{element.Name}' definitions");
            return true;
        }

        internal static void GotoDefn(ITextView TextView)
        {
            try
            {
                ModelWalker.Suspend();
                var result = TextView.GetSymbolUnderCursor(out var state, out var location, out _);
                //
                ThreadHelper.ThrowIfNotOnUIThread();
                result = Targets(result);
                if (location != null)
                {
                    // the statement's tokens from the token source on the new path (no lex of the lazy version), as Find All
                    // References; the time of the token list and the overload pick is logged
                    var watch = System.Diagnostics.Stopwatch.StartNew();
                    var tokens = Commands.TargetUnderCursor.CursorTokens(location);
                    double tokensMs = watch.Elapsed.TotalMilliseconds;
                    result = Overloads(result, tokens, location.Position, id => SymbolResolver.TypeOf(location, id));
                    Logger.Information(FormattableString.Invariant(
                        $"GotoDefinition overloads pos={location.Position} tokens={tokens?.Count ?? -1} tokensms={tokensMs:F3} ms={watch.Elapsed.TotalMilliseconds:F3} targets={result.Count}"));
                }
                if (result.Count == 1)
                {
                    Goto(result[0], TextView, state);
                    return;
                }
                if (result.Count > 1)
                {
                    var window = new GotoDefinitionResultsWindow(result, TextView, state);
                    window.Show();
                    return;
                }
            }
            catch (Exception ex)
            {
                Logger.Exception(ex, "Goto failed");
            }
            finally
            {
                ModelWalker.Resume();
            }
        }

        /// <summary>
        /// At a call site, the overloads that take these arguments (count, then the types that are known), as Find
        /// References and Go To Implementation pick them: one left means F12 jumps there. Without a call, or when the
        /// arguments rule nothing out, all targets stay and F12 shows the list as before.
        /// </summary>
        internal static IList<IXSymbol> Overloads(IList<IXSymbol> targets, IList<IToken> tokens, int position, Func<IToken, string> identifierType)
        {
            if (targets.Count < 2 || tokens == null)
                return targets;
            return OverloadFilter.Filter(targets, OverloadFilter.ArgumentsAt(tokens, position), identifierType);
        }

        /// <summary>
        /// The symbols F12 can go to. A keyword (the caret on <c>CLASS</c>) has no definition: like nothing found, not
        /// "Cannot navigate". Files that are included more than once because of multi targetting are deduplicated.
        /// </summary>
        internal static IList<IXSymbol> Targets(IList<IXSymbol> symbols)
        {
            IList<IXSymbol> deduped = new List<IXSymbol>();
            HashSet<string> files = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
            foreach (var item in symbols)
            {
                if (item is XKeywordSymbol)
                    continue;
                if (item is XSourceEntity source)
                {
                    var file = source.File?.FullPath;
                    var line = source.Range.StartLine;
                    var key = file + ":" + line.ToString();
                    if (!files.Contains(key))
                    {
                        files.Add(key);
                        deduped.Add(item);
                    }
                }
                else
                {
                    deduped.Add(item);
                }
            }
            return deduped;
        }

        private static void DeleteFolderRecursively(DirectoryInfo directory, bool IncludeFiles)
        {
            // Scan all files in the current path
            if (IncludeFiles)
            {
                foreach (FileInfo file in directory.GetFiles())
                {
                    file.Attributes &= ~FileAttributes.ReadOnly;
                    file.Delete();
                }
            }

            DirectoryInfo[] subDirectories = directory.GetDirectories();

            // Scan the directories in the current directory and call this method
            // again to go one level into the directory tree
            foreach (DirectoryInfo subDirectory in subDirectories)
            {
                DeleteFolderRecursively(subDirectory, true);
                subDirectory.Attributes &= ~FileAttributes.ReadOnly;

                subDirectory.Delete();
            }
        }

        static string WorkFolder = null;
        static Stream Semaphore = null;
        const string semName = "XSharp.Busy";
        private static XAssembly asmName = null;
        private static string LookupXml(IXSymbol key)
        {
            return XSharpXMLDocMember.GetDoc(asmName, key);
        }

        internal static XSourceEntity FindSystemElement(XPETypeSymbol petype, XPESymbol element)
        {
            if (element is XPEMemberSymbol mem && mem.IsExtension)
            {
                petype = mem.DeclaringTypeSym;
            }
            var xFile = CreateFileForSystemType(petype, element);
            return FindElementInFile(xFile, petype, element);
        }

        private static void GotoSystemType(ITextView TextView, XPETypeSymbol petype, XPESymbol element)
        {
            var entity = FindSystemElement(petype, element);
            if (entity == null || entity.File == null)
                return;
            var xFile = entity.File;
            var file = TextView.TextBuffer.GetFile();
            // Copy references to the Orphan file project so type lookup works as expected
            var orphProject = XSolution.OrphanedFilesProject;
            var project = file.Project;
            if (project != orphProject)
            {
                orphProject.ClearAssemblyReferences();
                foreach (var asm in project.AssemblyReferences)
                {
                    orphProject.AddAssemblyReference(asm.FileName);
                }
            }
            // Note that the line numbers in the list are 0 based. OpenDocument also wants a 0 based line number
            XDocuments.Open(xFile.FullPath, entity.Range.StartLine, 0, true);

        }

        private static XSourceEntity FindElementInFile(XFile file, XPETypeSymbol petype, XSymbol element)
        {
            var walker = new SourceWalker(file, false);
            walker.Parse(false);
            var entities = walker.EntityList;
            if (petype.IsFunctionsClass)
            {
                foreach (var entity in entities)
                {
                    if (entity.Name == element.Name)
                    {
                        if (entity is IXMemberSymbol m1 && element is IXMemberSymbol m2)
                        {
                            if (m1.Prototype == m2.Prototype)
                                return entity;
                        }
                        else if (entity.FullName == element.FullName)
                        {
                            return entity;
                        }
                    }
                }
            }
            else
            {
                foreach (var entity in entities)
                {
                    if (element is IXTypeSymbol && entity is IXTypeSymbol)
                        return entity;
                    if (entity.Name == element.Name)
                    {
                        if (entity is IXMemberSymbol m1 && m1.IsExtension && element is IXMemberSymbol m2)
                        {
                            if (m1.ParameterList == m2.ParameterList)
                                return entity;
                        }
                        if (entity.FullName == element.FullName)
                            return entity;
                        break;
                    }
                }
            }
            return null;
        }
        private static XFile CreateFileForSystemType(XPETypeSymbol petype, XPESymbol element)
        {
            asmName = petype.Assembly;
            bool mustCreate = false;
            if (Semaphore == null)
            {
                // we create a semaphore file in the workfolder to make sure that if 2 copies of VS are running
                // that we will not delete the files from the other copy
                var tempFolder = XSolution.TempFolder;
                var semFile = Path.Combine(tempFolder, semName);
                // clean up files from previous run
                if (Directory.Exists(tempFolder))
                {
                    if (File.Exists(semFile))
                    {
                        try
                        {
                            File.Delete(semFile);
                            DeleteFolderRecursively(new DirectoryInfo(tempFolder), false);
                        }
                        catch
                        {
                            // if deletion fails, other copy of VS is running, so do not delete the folder
                        }
                    }
                }
                if (!Directory.Exists(tempFolder))
                {
                    Directory.CreateDirectory(tempFolder);
                }
                WorkFolder = tempFolder;
                if (!File.Exists(semFile))
                    Semaphore = File.Create(semFile);
            }
            var ns = petype.Namespace + "." + petype.Assembly.Version;
            ns = petype.Assembly.DisplayName+"\\"+ns;
            var name = petype.Name;
            var nspath = Path.Combine(WorkFolder, ns);
            if (!Directory.Exists(nspath))
            {
                Directory.CreateDirectory(nspath);
            }
            var fileName = petype.Name;
            foreach (var c in Path.GetInvalidFileNameChars())
            {
                fileName = fileName.Replace(c, '_');
            }
            var temp = Path.Combine(nspath, fileName) + Constants.SourceFileExtension;
            var fi = new FileInfo(temp);
            mustCreate = !fi.Exists || fi.Length < 10;
            if (mustCreate)
            {
                ThreadHelper.JoinableTaskFactory.Run(async () =>
                {
                    await VS.StatusBar.ShowMessageAsync("Generating reference source for " + petype.FullName);
                    await VS.StatusBar.StartAnimationAsync(StatusAnimation.General);
                    var aLines = XClassCreator.Create(petype, LookupXml);
                    File.WriteAllLines(temp, aLines, System.Text.Encoding.UTF8);
                    File.SetAttributes(temp, FileAttributes.ReadOnly);
                    await VS.StatusBar.ClearAsync();
                    await VS.StatusBar.EndAnimationAsync(StatusAnimation.General);

                });
            }
            var xFile = XSolution.AddOrphan(temp);
            return xFile;
            }

        internal static void WriteOutputMessage(string strMessage)
        {
            if (XSettings.EnableCodeCompletionLog && XSettings.EnableLogging)
            {
                Logger.Information(strMessage);
            }
        }
    }
}

