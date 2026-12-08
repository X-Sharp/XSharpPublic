//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System.Collections.Concurrent
USING System.IO
USING XSharp.Settings

BEGIN NAMESPACE XSharpModel
    STATIC CLASS XSolution
    // Fields
    STATIC PRIVATE _orphanedFilesProject := NULL AS XProject
    PUBLIC CONST BuiltInFunctions_prg := "BuiltInFunctions.prg" as STRING
    PUBLIC CONST TempFolderName := "XSharp.Intellisense" as STRING
    STATIC PRIVATE _workDir as STRING
    STATIC PROPERTY TempFolder as string GET _workDir
    STATIC PROPERTY IsOpen as LOGIC GET !String.IsNullOrEmpty(_fileName)

    STATIC PRIVATE _projects AS ConcurrentDictionary<STRING, XProject>
    STATIC PRIVATE _fileName   AS STRING
    STATIC PRIVATE _sqldb      AS STRING
    STATIC PRIVATE _commentTokens AS List<XCommentToken>
    STATIC PRIVATE _afterOpenDone AS LOGIC      // AfterOpen() ran for the open solution, see Close()
    // Project files of CPS projects whose code models (one per TargetFramework) are not all created yet, see Close()
    STATIC PRIVATE _pendingModels AS ConcurrentDictionary<STRING, LOGIC>
    STATIC PROPERTY IsClosing  AS LOGIC AUTO
    STATIC PROPERTY IsShuttingDown  AS LOGIC AUTO

        // OrphanedFiles Project is always open, so at least 1
    STATIC PROPERTY FileName AS STRING GET _fileName
    STATIC PROPERTY BuiltInFunctions AS STRING AUTO
    STATIC PROPERTY CommentTokens AS IList<XCommentToken> GET _commentTokens
    STATIC PROPERTY Projects AS IList<XProject> get _projects:Values:ToArray()
    STATIC PROPERTY HasProjects as LOGIC
        GET
            FOREACH var project IN _projects:Values
                IF project != _orphanedFilesProject
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN FALSE
        END GET

    END PROPERTY


        // Methods
    STATIC CONSTRUCTOR
        _projects := ConcurrentDictionary<STRING, XProject>{StringComparer.OrdinalIgnoreCase}
        _pendingModels := ConcurrentDictionary<STRING, LOGIC>{StringComparer.OrdinalIgnoreCase}
        IsClosing   := FALSE
        _commentTokens := List < XCommentToken >{}
	END CONSTRUCTOR

    STATIC METHOD SetCommentTokens( aTokens AS IList<XCommentToken>) AS VOID
        _commentTokens:Clear()
        _commentTokens:AddRange(aTokens)
	END METHOD

    STATIC PRIVATE METHOD _ClearFolder(directory as DirectoryInfo, lDeleteFiles as LOGIC) AS VOID
        if lDeleteFiles
            foreach file as FileInfo in directory:GetFiles()
                _DeleteFile(file:FullName)
            next
        endif
        var subDirectories := directory:GetDirectories()

        // Scan the directories in the current directory and call this method
        // again to go one level into the directory tree
        foreach var subDirectory in subDirectories
            _ClearFolder(subDirectory, true)
            subDirectory:Attributes &= ~FileAttributes.ReadOnly
            subDirectory:Delete()
        next
	END METHOD


    STATIC PRIVATE METHOD _DeleteFile(cFileName AS STRING) AS LOGIC
        TRY
            IF System.IO.File.Exists(cFileName)
                System.IO.File.SetAttributes(cFileName, FileAttributes.Normal)
                System.IO.File.Delete(cFileName)
            ENDIF
            RETURN TRUE
        CATCH
            // the file may be in use or so
            NOP
        END TRY
        RETURN FALSE
	END METHOD


    STATIC METHOD CreateBuiltInFunctions(folder as STRING) AS VOID
        TRY
            BuiltInFunctions := Path.Combine(folder, BuiltInFunctions_prg)
            _DeleteFile(BuiltInFunctions)

            _workDir := Path.GetTempPath()
            _workDir := Path.Combine(_workDir,TempFolderName )
            IF !Directory.Exists(_workDir)
                Directory.CreateDirectory(_workDir)
            ELSE
                _ClearFolder(DirectoryInfo{_workDir}, FALSE)
            ENDIF
            BuiltInFunctions := Path.Combine(_workDir, BuiltInFunctions_prg)
            _DeleteFile(BuiltInFunctions)
            System.IO.File.WriteAllText(BuiltInFunctions, XSharpBuiltInFunctions(BuiltInFunctions))
            System.IO.File.SetAttributes(BuiltInFunctions, FileAttributes.ReadOnly)
        CATCH e as Exception
            XSettings.Exception(e)
            BuiltInFunctions := ""
        END TRY

    STATIC METHOD Open(cFile as STRING) AS VOID
        XSettings.Information("XModel.Solution.OpenSolution() "+cFile)
        IF IsOpen
            IF String.Compare(_fileName, cFile, TRUE) == 0
                XSettings.Information("XModel.Solution.OpenSolution() File was already open"+cFile)
                RETURN
            ENDIF
            Close()
        ENDIF
        _afterOpenDone := FALSE
        _fileName := cFile
        var folder := Path.GetDirectoryName(_fileName)
        folder     := Path.Combine(folder, ".vs")
        IF ! Directory.Exists(folder)
            Directory.CreateDirectory(folder)
        ENDIF
        VAR extension := Path.GetExtension(_fileName)
        if extension:ToLower():EndsWith("slnx")
            folder    := Path.Combine(folder, Path.GetFileName(_fileName))
        else
            folder    := Path.Combine(folder, Path.GetFileNameWithoutExtension(_fileName))
        endif
        IF ! Directory.Exists(folder)
            Directory.CreateDirectory(folder)
        ENDIF
        CreateBuiltInFunctions(folder)
        _sqldb    := Path.Combine(folder, "X#Model.xsdb")
        // the database records the parser that filled it (Db_Parser): fix the parser before it opens
        XSettings.FixUseNewParserFromSettingsFile()
        XDatabase.CreateOrOpenDatabase(_sqldb)
	END METHOD

    STATIC METHOD AfterOpen() AS VOID
        // Projects that are no longer part of the solution are deleted when it closes, see Close()
        FOREACH var project in _projects:Values
            XDatabase.Read(project)
            ModelWalker.AddProject(project)
            IF System.IO.File.Exists(BuiltInFunctions)
                project:AddFile(BuiltInFunctions)
            ENDIF
        NEXT
        _afterOpenDone := TRUE
        ModelWalker.Start()
	END METHOD

    /// <summary>
    /// Called by the CPS project system: TRUE while code models of the project are still to be created. The models
    /// of the TargetFrameworks of a cross targeting project are created asynchronously, after AfterOpen().
    /// </summary>
    STATIC METHOD SetModelsPending(projectFile AS STRING, pending AS LOGIC) AS VOID
        IF String.IsNullOrEmpty(projectFile)
            RETURN
        ENDIF
        IF pending
            _pendingModels[projectFile] := TRUE
        ELSE
            _pendingModels:TryRemove(projectFile, OUT VAR _)
        ENDIF
	END METHOD

    STATIC METHOD AddOrphan(fileName as STRING) AS XFile
        OrphanedFilesProject:AddFile(fileName)
        return OrphanedFilesProject:FindXFile(fileName)
	END METHOD


    INTERNAL STATIC METHOD Add(project AS XProject) AS LOGIC
        RETURN XSolution.Add(project:NameId, project)
	END METHOD


    INTERNAL STATIC METHOD Add(projectName AS STRING, project AS XProject) AS LOGIC
        XSettings.Information("XModel.Solution.Add() "+projectName+" "+project.FileName)
        IF _projects:ContainsKey(projectName)
            RETURN FALSE
        ENDIF
        VAR lOk := _projects:TryAdd(projectName, project)
        IF lOk .and. IsOpen
            XDatabase.Read(project)
        ENDIF
        RETURN lOk
	END METHOD


    STATIC METHOD Close() AS VOID
        IF IsOpen
            XSettings.Information("XModel.Solution.CloseSolution()" + _fileName)
            // VS ignores exceptions from the close events without logging them. An exception here used to leave
            // the solution half closed: the database closed but IsOpen still TRUE, so opening the same solution
            // again did not open the database. Log every exception and always reset the solution state.
            TRY
                ModelWalker.Stop()
                // Projects removed from the solution and TargetFrameworks that are no longer used. Not when the
                // solution closes while it is still loading: then projects that are still part of it were not read yet.
                IF ! _afterOpenDone
                    XSettings.Information("XModel.Solution.CloseSolution() still loading, no projects deleted")
                ELSEIF ! _pendingModels:IsEmpty
                    XSettings.Information("XModel.Solution.CloseSolution() code models still pending for " + ;
                        String.Join(", ", _pendingModels:Keys) + ", no projects deleted")
                ELSE
                    XDatabase.DeleteProjectsNotInSession()
                ENDIF
                XDatabase.CloseDatabase(_sqldb)

                // Empty the project list before closing the projects. XProject:Close() calls XSolution.Remove(),
                // which then returns immediately instead of removing the project from every other project's
                // references. That cleanup is useless when the whole solution goes away, and each removed
                // assembly reference re-resolved the references of that project, which took minutes in large solutions.
                VAR projects := _projects:Values:ToArray()
                _projects:Clear()
                FOREACH VAR project IN projects
                    // One project that fails to close must not keep the others open
                    TRY
                        project:Close()
                    CATCH e AS Exception
                        XSettings.Information("XModel.Solution.CloseSolution() failed to close project " + project:Name)
                        XSettings.Exception(e)
                    END TRY
                NEXT
            CATCH e AS Exception
                XSettings.Exception(e)
            FINALLY
                _afterOpenDone := FALSE
                _pendingModels:Clear()
                SystemTypeController.Clear()
                _orphanedFilesProject := NULL
                _fileName  := NULL
            END TRY
        ENDIF
	END METHOD

    STATIC METHOD FileClose(fileName AS STRING) AS VOID
        IF FindFile(fileName):Project == _orphanedFilesProject
            _orphanedFilesProject:RemoveFile(fileName)
        ENDIF
	END METHOD

    STATIC METHOD FindFile(fileName AS STRING) AS XFile
        FOREACH VAR project IN _projects
            VAR file := project:Value:FindXFile(fileName)
            IF file != NULL
                RETURN file
            ENDIF
        NEXT
        RETURN NULL
	END METHOD

    STATIC METHOD FindFullPath(fullPath AS STRING) AS XFile
        FOREACH VAR project IN _projects
            VAR file := project:Value:FindXFile(fullPath)
            IF file != NULL
                RETURN file
            ENDIF
        NEXT
        RETURN NULL
	END METHOD

    STATIC METHOD FindProject(idProject as INT64) AS XProject
        FOREACH VAR project IN _projects:Values
            IF project:Id == idProject
                RETURN project
            ENDIF
        NEXT
        RETURN NULL
	END METHOD

    STATIC METHOD FindProject(projectFile AS STRING, framework as STRING) AS XProject
        LOCAL project AS XProject
        projectFile := System.IO.Path.GetFileNameWithoutExtension(projectFile)
        project := NULL
        var key := projectFile
        if !String.IsNullOrEmpty(framework)
            key += ":" + framework
        endif
        IF _projects:TryGetValue(key, OUT project) .AND. project != NULL
            RETURN project
        ENDIF
        RETURN NULL
	END METHOD


    STATIC METHOD FindProjectByFileName(projectFile AS STRING) AS XProject
        FOREACH var project in _projects:Values
            IF String.Compare(project:FileName, projectFile, StringComparison.OrdinalIgnoreCase) == 0
                RETURN project
            ENDIF
        NEXT
        RETURN NULL
	END METHOD

    INTERNAL STATIC METHOD Remove(projectName AS STRING) AS LOGIC
        XSettings.Information("XModel.Solution.Remove() "+projectName)
        IF _projects:ContainsKey(projectName)
            VAR result := _projects:TryRemove(projectName, OUT VAR p)
            IF (p != NULL)
                FOREACH otherProject AS XProject IN _projects:Values
                    otherProject:RemoveProjectReference(p:FileName)
                NEXT
            ENDIF
            RETURN result
        ENDIF
        RETURN FALSE

    INTERNAL STATIC METHOD RenameProject(oldName AS STRING, newName AS STRING) AS VOID
         XSettings.Information("XModel.Solution.RenameProject() "+oldName+" "+newName)
        IF _projects:ContainsKey(oldName)
            _projects:TryRemove(oldName, OUT VAR project)
            IF project != NULL
                _projects:TryAdd(newName, project)
            ENDIF
        ENDIF
	END METHOD

    INTERNAL STATIC METHOD Remove(project AS XProject) AS LOGIC
        IF project != NULL .AND. project:ProjectNode != NULL  .AND. _projects:Count > 0
            RETURN XSolution.Remove(project:NameId)
        ENDIF
        RETURN FALSE
	END METHOD

    STATIC METHOD WalkFile(fileName AS STRING) AS VOID
        VAR file := FindFile(fileName)
        IF file != NULL
            ModelWalker.FileWalk(file)
        ENDIF
        RETURN
	END METHOD

    STATIC METHOD CreateOrphanedFilesProject() AS VOID
        var prj := OrphanedFilesProject{}
        _orphanedFilesProject := XProject{prj}
        _orphanedFilesProject:Name := prj:Name
        VAR projectNode := (OrphanedFilesProject)(_orphanedFilesProject:ProjectNode)
        projectNode:Project := _orphanedFilesProject
        IF _projects:TryAdd(prj:Name, _orphanedFilesProject)
            projectNode:Project:AddAssemblyReference(TYPEOF(STRING):Assembly:Location)
        ENDIF
	END METHOD

    STATIC METHOD SetStatusBarText(cText AS STRING) AS VOID
        XSettings.SetStatusBarText(cText)
	END METHOD

    STATIC METHOD SetStatusBarProgress(cMessage as STRING, nItem AS LONG, nTotal as LONG) AS VOID
        XSettings.SetStatusBarProgress(cMessage, nItem, nTotal)
	END METHOD

    STATIC METHOD SetStatusBarAnimation(onOff AS LOGIC, id AS SHORT) AS VOID
        XSettings.SetStatusBarAnimation(onOff, id)
	END METHOD

   STATIC PROPERTY OrphanedFilesProject AS XProject
        GET
            IF _orphanedFilesProject == NULL
                CreateOrphanedFilesProject()
            ENDIF
            RETURN _orphanedFilesProject
        END GET
    END PROPERTY

    END CLASS

END NAMESPACE

