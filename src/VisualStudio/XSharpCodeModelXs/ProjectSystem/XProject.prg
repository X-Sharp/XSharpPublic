//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System.IO
USING System.ComponentModel
USING System.Text
USING System.Threading.Tasks
USING LanguageService.CodeAnalysis
USING LanguageService.CodeAnalysis.XSharp
USING System.Collections.Concurrent
USING System.Reflection
USING XSharp.Settings
USING System.Linq

#pragma options ("az", ON)
NAMESPACE XSharpModel
[DebuggerDisplay("{NameId,nq}")];
CLASS XProject
#region Fields
    // Fields
    PROTECTED _id    := -1                    AS INT64
    PRIVATE _framework                          AS STRING
    PRIVATE _AssemblyReferences					AS List<XAssembly>
    PRIVATE _AssemblyDict					    AS XDictionary<INT64 ,XAssembly>
    PRIVATE _AssemblyTypeCache                  AS XDictionary<STRING, XPETypeSymbol>
    PRIVATE _assemblyReadCount                  AS INT64
    PRIVATE _parseOptions := NULL			    AS XParseOptions
    PRIVATE _projectNode						AS IXSharpProject
    PRIVATE _projectOutputDLLs					AS ConcurrentDictionary<STRING, STRING>
    PRIVATE _ReferencedProjects					AS List<XProject>
    PRIVATE _StrangerProjects						AS List<Object>
    PRIVATE _unprocessedAssemblyReferences		AS List<STRING>
    PRIVATE _unprocessedProjectReferences		AS List<STRING>
    PRIVATE _unprocessedStrangerProjectReferences	AS List<STRING>
    PRIVATE _failedStrangerProjectReferences   AS List<STRING>
    PRIVATE _OtherFilesDict					   as XFileDictionary
    PRIVATE _SourceFilesDict				   as XFileDictionary
    PRIVATE _FunctionClasses                   AS List<STRING>
    PRIVATE _ImplicitNamespaces                AS List<STRING>
    PRIVATE _dependentProjectList              AS STRING
    PRIVATE _dependentAssemblyList             AS STRING
    PRIVATE _name                              AS STRING
    PRIVATE _fileName                          AS STRING
    PRIVATE _lastRefCheck                      AS DateTime
    PRIVATE _resolvingReferences               AS LOGIC
    private _globalUsings                      AS List<STRING>
    private _globalStaticUsing                 AS List<STRING>
    // A version counter rather than a dirty flag. Rebuilding the lists queries the
    // database, so it must not happen once per saved file - but a flag cleared at the
    // start of the rebuild lets every other thread believe the lists are current while
    // they are still the old ones, and silently loses an invalidation that arrives while
    // the query is running. Comparing "built" against "current" has neither problem.
    // They start out different, so the first reader fills the lists even when the project
    // is opened from an up to date database and no file is ever written.
    private _globalUsingsVersion               := 1 AS LONG
    private _globalUsingsBuilt                 := 0 AS LONG
    private _globalUsingsGate                  AS OBJECT
    // We only read generated source files again when the projectfile was changed
    private _GeneratedSourceFilesDict	       as XFileDictionary
    private _projectFileDateTime               := DateTime.MinValue AS DateTime
    private _intermediateOutputPath                 AS STRING

    PRIVATE _cachedAllNamespaces               AS IList<STRING>
    PRIVATE _cachedUsingStatics                AS IList<STRING>
    PUBLIC  FileWalkComplete				     AS XProject.OnFileWalkComplete
    PUBLIC  ProjectWalkComplete				 AS XProject.OnProjectWalkComplete

#endregion
#region Properties
    PROPERTY Id   AS INT64                     GET _id INTERNAL SET _id := value
    PROPERTY FileWalkCompleted                 AS LOGIC AUTO
    PROPERTY FileName                          AS STRING GET _fileName
    PROPERTY HasFiles                          AS LOGIC GET _SourceFilesDict:Keys:Count > 0 .or. _OtherFilesDict:Keys:Count > 0 .or. _GeneratedSourceFilesDict:Keys:Count > 0
    PROPERTY Framework                         AS STRING GET _framework
    PROPERTY DisplayName                       AS STRING
        GET
            if String.IsNullOrEmpty(self:_framework)
                return _projectNode?.DisplayName
            ENDIF
            return _projectNode?.DisplayName + " (" + _framework + ")"
        END GET
    END PROPERTY
    property GlobalUsings                      AS List<STRING> GET SELF:EnsureGlobalUsings():_globalUsings
    property GlobalStaticUsings                AS List<STRING> GET SELF:EnsureGlobalUsings():_globalStaticUsing

    PROPERTY DependentAssemblyList             AS STRING
        GET
            IF String.IsNullOrEmpty(_dependentAssemblyList)
                SELF:_AssemblyDict := XDictionary<INT64, XAssembly>{}
                SELF:_AssemblyTypeCache  := XDictionary<STRING, XPETypeSymbol>{}
                VAR result := ""
                var core := SystemTypeController.mscorlib
                if core != null
                    result := core:Id:ToString()
                ENDIF
                FOREACH VAR assembly IN SELF:AssemblyReferences:ToArray()
                    _AssemblyDict:Add(assembly:Id, assembly)
                    IF result:Length > 0
                        result += ","
                    ENDIF
                    result += assembly:Id:ToString()
                NEXT
                if core != NULL
                    IF ! _AssemblyDict.ContainsKey(core:Id)
                        _AssemblyDict:Add(core:Id, core)
                        _AssemblyReferences:Add(core)
                    endif
                endif
                _dependentAssemblyList := result
            ENDIF
            RETURN _dependentAssemblyList

        END GET
    END PROPERTY

    PROPERTY DependentProjectList              AS STRING
        GET
            IF String.IsNullOrEmpty(_dependentProjectList) .OR. ;
                    (_dependentProjectList == SELF:Id:ToString() .AND. _ReferencedProjects:Count > 0)
                VAR result := ""
                result := SELF:Id:ToString()
                FOREACH VAR dependent IN _ReferencedProjects:ToArray()
                    result += ","
                    result += dependent:Id:ToString()
                NEXT
                _dependentProjectList := result
            ENDIF
            RETURN _dependentProjectList

        END GET
    END PROPERTY

    PROPERTY Dialect                           AS XDialect
        GET
            TRY
                IF _parseOptions != NULL
                    RETURN _parseOptions:Dialect
                ENDIF
            CATCH e AS Exception
                XSettings.Exception(e)
            END TRY
            RETURN XDialect.Core

        END GET
    END PROPERTY
    PROPERTY FunctionClasses AS List<STRING>
        GET
            IF _FunctionClasses == NULL
                VAR result := List<STRING>{}
                result.Add(XLiterals.GlobalName)
                FOREACH VAR asm IN SELF:AssemblyReferences:ToArray()
                    VAR gcn := asm:GlobalClassName
                    IF !String.IsNullOrEmpty(gcn) .AND.  result:IndexOf(gcn) == -1
                        result:Add(gcn)
                    ENDIF
                NEXT
                _FunctionClasses := result
            ENDIF
            RETURN _FunctionClasses
        END GET
    END PROPERTY

    PROPERTY ImplicitNamespaces AS List<STRING>
        GET
            IF _ImplicitNamespaces == NULL
                VAR result := List<STRING>{}
                IF SELF:ParseOptions:ImplicitNamespace
                    FOREACH project AS XProject IN SELF:ReferencedProjects:ToArray()
                        VAR ns := project:ProjectNode?:ParseOptions?:DefaultNamespace
                        IF ! String.IsNullOrEmpty(ns) .AND. result:IndexOf(ns) == -1
                            result:Add(ns)
                        ENDIF
                    NEXT
                    FOREACH VAR asm IN SELF:AssemblyReferences:ToArray()
                        IF asm:IsXSharp
                            FOREACH VAR ns IN asm:ImplicitNamespaces
                                IF result:IndexOf(ns) == -1
                                    result:Add(ns)
                                ENDIF
                            NEXT
                        ENDIF
                    NEXT
                ENDIF
                _ImplicitNamespaces := result
            ENDIF
            RETURN _ImplicitNamespaces
        END GET
    END PROPERTY

    PROPERTY IncludeFiles as List<string>
        GET
            return XDatabase.GetProjectIncludeFiles(SELF)
        END GET
    END PROPERTY

    // Close() clears _projectNode while a background parse of the project may still resolve types
    PROPERTY RootNamespace as STRING GET _projectNode?:RootNameSpace DEFAULT ""
#endregion

    CONSTRUCTOR(project AS IXSharpProject)
        SELF(project,"", project:Url)
    CONSTRUCTOR(project AS IXSharpProject, Framework as string, FileName as STRING)
        SUPER()
        SELF:_framework := Framework
        SELF:_AssemblyReferences := List<XAssembly>{}
        SELF:_AssemblyTypeCache  := XDictionary<STRING, XPETypeSymbol>{}
        SELF:_unprocessedAssemblyReferences       := List<STRING>{}
        SELF:_unprocessedProjectReferences        := List<STRING>{}
        SELF:_unprocessedStrangerProjectReferences:= List<STRING>{}
        SELF:_failedStrangerProjectReferences     := List<STRING>{}
        SELF:_globalUsings                        := List<STRING>{}
        SELF:_globalStaticUsing                   := List<STRING>{}
        SELF:_globalUsingsGate                    := OBJECT{}
        SELF:_projectOutputDLLs := ConcurrentDictionary<STRING, STRING>{StringComparer.OrdinalIgnoreCase}
        SELF:_ReferencedProjects := List<XProject>{}
        SELF:_StrangerProjects := List<Object>{}
        SELF:_projectNode := project
        SELF:_SourceFilesDict           := XFileDictionary{SELF}
        SELF:_OtherFilesDict            := XFileDictionary{SELF}
        SELF:_GeneratedSourceFilesDict  := XFileDictionary{SELF}
        SELF:_fileName          := FileName
        SELF:_name              := System.IO.Path.GetFileNameWithoutExtension(FileName)
        SELF:_lastRefCheck      := DateTime.MinValue
        SELF:_cachedAllNamespaces   := NULL
        SELF:_cachedUsingStatics   := NULL

        SELF:IsLoaded := TRUE
        SELF:FileWalkCompleted := FALSE
        XSolution.Add(SELF)
        var cFile := XSolution.BuiltInFunctions
        IF ! String.IsNullOrEmpty(cFile) .and. System.IO.File.Exists(cFile)
            SELF:AddFile(cFile)
        ENDIF

    PUBLIC METHOD Close() AS VOID
        ModelWalker.RemoveProject(SELF)
        XSolution.Remove(SELF)
        _projectNode := NULL
        SELF:UnLoad()
        RETURN

    PRIVATE METHOD _clearTypeCache() AS VOID
        SELF:_ImplicitNamespaces    := NULL
        SELF:_dependentAssemblyList := NULL
        SELF:_cachedAllNamespaces   := NULL
        SELF:_cachedUsingStatics   := NULL
        SELF:_AssemblyTypeCache := NULL
        RETURN

#region AssemblyReferences
    METHOD RefreshReferences(asmList as IList<string>) AS VOID
        if SELF:ProjectNode == null
		   RETURN
		ENDIF
        var oldAsm := XDictionary<string, string>{StringComparer.OrdinalIgnoreCase}
        var newAsm := List<string>{}
        SELF:LogReferenceMessage("RefreshReferences , old "+SELF:AssemblyReferenceNames:Count:ToString()+" new "+asmList:Count:ToString())
        foreach var name in SELF:AssemblyReferenceNames
            oldAsm:Add(name, name)
        next

        var folder := Path.GetDirectoryName(SELF:ProjectNode:Url)
        FOREACH var asmFile in asmList
            var cAsm := asmFile
            if !Path.IsPathRooted(cAsm)
                cAsm := Path.Combine(folder, cAsm)
            endif
            if oldAsm:ContainsKey(cAsm)
                oldAsm:Remove(cAsm)
            else
                newAsm:Add(cAsm)
            endif
        next
        FOREACH var item in oldAsm
            SELF:RemoveAssemblyReference(item:Value)
        NEXT
        FOREACH var item in newAsm
            SELF:AddAssemblyReference(item)
        NEXT
        RETURN

    METHOD AddAssemblyReference(Path AS STRING) AS VOID
        IF ! String.IsNullOrEmpty(Path)
            IF _AssemblyReferences:Any( { asm as XAssembly => asm:FileName:ToLower() == Path.ToLower()} )
                RETURN
            endif
            SELF:LogReferenceMessage("AddAssemblyReference: "+Path)
            SELF:_clearTypeCache()
            BEGIN LOCK _unprocessedAssemblyReferences
                IF ! _unprocessedAssemblyReferences:Contains(Path)
                    _unprocessedAssemblyReferences.Add(Path)
                ENDIF
            END LOCK
        ENDIF

    METHOD ClearAssemblyReferences() AS VOID
        SELF:LogReferenceMessage("ClearAssemblyReferences() ")
        SELF:_clearTypeCache()
        FOREACH VAR asm IN SELF:_AssemblyReferences:ToArray()
            asm:RemoveProject(SELF)
        NEXT
        SELF:_AssemblyReferences:Clear()

    METHOD LogReferenceMessage(message as string) AS VOID
        IF XSettings.EnableReferenceInfoLog
            SELF:WriteOutputMessage(message)
        ENDIF
    METHOD LogTypeMessage(message as string) AS VOID
        IF XSettings.EnableTypelookupLog
            SELF:WriteOutputMessage(message)
        ENDIF

    METHOD RemoveAssemblyReference(FileName AS STRING) AS VOID
        LOCAL removed := FALSE AS LOGIC
        IF ! String.IsNullOrEmpty(FileName)
            SELF:_clearTypeCache()
            BEGIN LOCK _unprocessedAssemblyReferences
                IF _unprocessedAssemblyReferences:Contains(FileName)
                    SELF:LogReferenceMessage("RemoveAssemblyReference() "+FileName)
                    _unprocessedAssemblyReferences.Remove(FileName)
                    removed := TRUE
                ENDIF
            END LOCK
            FOREACH VAR asm IN SELF:_AssemblyReferences:ToArray()
                IF String.Equals(asm:FileName, FileName, System.StringComparison.OrdinalIgnoreCase)
                    SELF:LogReferenceMessage("RemoveAssemblyReference() "+FileName)
                    SELF:_AssemblyReferences:Remove(asm)
                    removed := TRUE
                    EXIT
                ENDIF
            NEXT
            IF removed
                SELF:SaveAssemblyReferencesToDatabase()
            endif
        ENDIF

    PRIVATE METHOD LoadReference(cDLL AS STRING) AS VOID
        IF ! String.IsNullOrEmpty(cDLL)
            VAR assemblyInfo := SystemTypeController.LoadAssembly(cDLL)
            SELF:_AssemblyReferences:Add(assemblyInfo)
            assemblyInfo:AddProject(SELF)
        ENDIF
        RETURN

    PRIVATE METHOD ResolveUnprocessedAssemblyReferences() AS VOID
        LOCAL Loaded AS List<STRING>
        //
        IF SELF:_unprocessedAssemblyReferences:Count > 0 .AND. ! XSettings.DisableAssemblyReferences
            SELF:LogReferenceMessage("ResolveUnprocessedAssemblyReferences()")
            Loaded := List<STRING>{}
            FOREACH Path AS STRING IN SELF:_unprocessedAssemblyReferences:ToArray()
                IF System.IO.File.Exists(Path)
                    SELF:LoadReference(Path)
                    Loaded:Add(Path)
                ENDIF
            NEXT
            IF Loaded:Count > 0
                FOREACH Path AS STRING IN Loaded
                    IF SELF:_unprocessedAssemblyReferences:Contains(Path)
                        SELF:_unprocessedAssemblyReferences:Remove(Path)
                    ENDIF
                NEXT
                SELF:_clearTypeCache()
                SELF:SaveAssemblyReferencesToDatabase()
            ENDIF


            XSolution.SetStatusBarText("")
        ENDIF
        RETURN
    PRIVATE METHOD SaveAssemblyReferencesToDatabase() as VOID
        if _unprocessedAssemblyReferences:Count == 0
            // Save Assembly-Project References to the Database
            // Use the field: the AssemblyReferences property calls ResolveReferences(), which may re-read assemblies
            XDatabase.SaveProjectAssemblyReferences(SELF, SELF:_AssemblyReferences)
        endif
    PROPERTY RefCheckTimeOut as LOGIC
        GET
            var now := DateTime.Now
            LOCAL diff := now - SELF:_lastRefCheck as TimeSpan
            IF diff:TotalSeconds < 15
                RETURN FALSE
            ENDIF
            SELF:_lastRefCheck := now
            RETURN TRUE
        END GET
    END PROPERTY

    METHOD ResolveReferences() AS VOID
        IF _resolvingReferences
            RETURN
        ENDIF
        TRY
            _resolvingReferences := TRUE
            IF SELF:RefCheckTimeOut
                IF SELF:hasUnprocessedReferences
                    SELF:LogReferenceMessage("<<-- ResolveReferences()")
                    XSolution.SetStatusBarText(String.Format("Loading referenced types for project {0}", SELF:Name))

                    TRY
                        SELF:ResolveUnprocessedAssemblyReferences()
                        SELF:ResolveUnprocessedProjectReferences()
                        SELF:ResolveUnprocessedStrangerReferences()
                        FOREACH DLL AS STRING IN SELF:_projectOutputDLLs:Values:ToArray()
                            VAR fullName := SystemTypeController.FindAssemblyByLocation(DLL)
                            LOCAL asm := NULL as XAssembly
                            if ! String.IsNullOrEmpty(fullName)
                                asm      := SystemTypeController.FindAssembly(fullName)
                            ENDIF
                            local lAdd := TRUE as LOGIC
                            IF asm != NULL .and. SELF:AssemblyReferences:Contains(asm)
                                lAdd := FALSE
                            ENDIF
                            IF lAdd
                                SELF:AddAssemblyReference(DLL)
                            ENDIF
                        NEXT
                        // repeat the assemblyreferences because we can have _projectOutputDLLs added to the list
                        SELF:ResolveUnprocessedAssemblyReferences()
                    CATCH
                        NOP
                    END TRY
                    SELF:LogReferenceMessage(">>-- ResolveReferences()")
                ENDIF
                SELF:RefreshAssemblyReferences()
            ENDIF
        FINALLY
            _resolvingReferences := FALSE
        END TRY
        RETURN

    METHOD RefreshAssemblyReferences as VOID
        // The cached types come from the last read of each assembly. Any read counts, also one by a lookup or
        // another project that shares the assembly, so compare the read counts instead of reading here only.
        LOCAL readCount := 0 AS INT64
        FOREACH asm as XAssembly in SELF:AssemblyReferences:ToArray()
            if asm:IsModifiedOnDisk .and. asm:Exists
                asm:Read()
            endif
            readCount += asm:ReadCount
        NEXT
        IF readCount != SELF:_assemblyReadCount
            SELF:_assemblyReadCount := readCount
            SELF:_AssemblyTypeCache?:Clear()
        ENDIF

    METHOD UpdateAssemblyReference(FileName AS STRING) AS VOID
        IF ! XSettings.DisableAssemblyReferences .AND. ! String.IsNullOrEmpty(FileName)
            SystemTypeController.LoadAssembly(FileName):AddProject(SELF)
        ENDIF

#endregion

 #region ProjectReferences
    METHOD FindProjectReference(Url AS STRING) AS XProject
        FOREACH VAR prj IN SELF:_ReferencedProjects
            IF String.Compare(prj:FileName, Url, TRUE) == 0
                RETURN prj
            ENDIF
        NEXT
        RETURN NULL

    STATIC METHOD IsXSharpProject(FileName as string) AS LOGIC
        if (String.IsNullOrEmpty(FileName))
            return false
        endif
        var ext := System.IO.Path.GetExtension(FileName)
        return String.Equals(ext, ".xsproj", StringComparison.OrdinalIgnoreCase) .or. String.Equals(ext, ".xsprj", StringComparison.OrdinalIgnoreCase)


    METHOD AddProjectReference(Url AS STRING) AS LOGIC
        IF !IsXSharpProject(Url)
            RETURN SELF:AddStrangerProjectReference(Url)
        ENDIF
        IF ! String.IsNullOrEmpty(Url)
            VAR prj := SELF:FindProjectReference(Url)
            IF (prj != NULL)
                // Project has already been added and has been resolved
                RETURN FALSE
            ENDIF
            SELF:_clearTypeCache()
            IF ! SELF:_unprocessedProjectReferences:Contains(Url)
                SELF:LogReferenceMessage("Add XSharp ProjectReference "+Url)
                SELF:_unprocessedProjectReferences:Add(Url)
                RETURN TRUE
            ENDIF
        ENDIF
        RETURN FALSE

    METHOD AddProjectOutput(sProjectURL AS STRING, sOutputDLL AS STRING) AS VOID
        IF ! String.IsNullOrEmpty(sProjectURL) .AND. ! String.IsNullOrEmpty(sOutputDLL)
            SELF:LogReferenceMessage("AddProjectOutput "+sProjectURL+"("+sOutputDLL+")")
            IF SELF:_projectOutputDLLs:ContainsKey(sProjectURL)
                SELF:_projectOutputDLLs:Item[sProjectURL] := sOutputDLL
            ELSE
                SELF:_projectOutputDLLs:TryAdd(sProjectURL, sOutputDLL)
            ENDIF
            LOCAL found := FALSE AS LOGIC
            FOREACH VAR asm IN SELF:AssemblyReferences:ToArray()
                IF String.Equals(asm:FileName, sOutputDLL,StringComparison.OrdinalIgnoreCase)
                    found := TRUE
                    EXIT
                ENDIF
            NEXT
            IF ! found
                SELF:_unprocessedAssemblyReferences:Add(sOutputDLL)
            ENDIF
            SELF:_clearTypeCache()
        ENDIF

    METHOD RemoveProjectOutput(sProjectURL AS STRING) AS VOID
        IF ! String.IsNullOrEmpty(sProjectURL)
            IF SELF:_projectOutputDLLs:ContainsKey(sProjectURL)
                SELF:LogReferenceMessage("RemoveProjectOutput() "+sProjectURL)
                SELF:RemoveProjectReferenceDLL(SELF:_projectOutputDLLs:Item[sProjectURL])
                SELF:_projectOutputDLLs:TryRemove(sProjectURL, OUT VAR _)
            ENDIF
            SELF:_clearTypeCache()
        ENDIF

    METHOD RemoveProjectReference(Url AS STRING) AS LOGIC
        IF ! String.IsNullOrEmpty(Url)
            LOCAL prj AS XProject
            SELF:_dependentProjectList  := ""
            SELF:_clearTypeCache()
            IF SELF:_unprocessedProjectReferences:Contains(Url)
                SELF:LogReferenceMessage("RemoveProjectReference() "+Url)
                SELF:_unprocessedProjectReferences:Remove(Url)
                RETURN TRUE
            ENDIF
            // The referenced project itself, not the first project in the solution with this file name: that may be
            // another TargetFramework of a cross targeting project, or nothing when the project was removed already.
            prj := SELF:FindProjectReference(Url)
            IF prj != NULL
                SELF:_ReferencedProjects:Remove(prj)
                SELF:_dependentProjectList  := ""
                RETURN TRUE
            ENDIF
            SELF:RemoveProjectOutput(Url)
        ENDIF
        RETURN FALSE

    METHOD RemoveProjectReferenceDLL(DLL AS STRING) AS VOID
        IF ! String.IsNullOrEmpty(DLL)
            SELF:LogReferenceMessage("RemoveProjectReferenceDLL() "+DLL)
            SELF:_clearTypeCache()
            SELF:RemoveAssemblyReference(DLL)
        ENDIF

    PRIVATE METHOD ResolveUnprocessedProjectReferences() AS VOID
        LOCAL existing AS List<STRING>
        LOCAL p AS XProject
        LOCAL OutputFile AS STRING
        IF SELF:_unprocessedProjectReferences:Count > 0  .AND. ! XSettings.DisableXSharpProjectReferences
            SELF:LogReferenceMessage("ResolveUnprocessedProjectReferences()")
            existing := List<STRING>{}
            FOREACH sProject AS STRING IN SELF:_unprocessedProjectReferences:ToArray()
                // The code model of the same TargetFramework when the referenced project has one
                p := NULL
                IF ! String.IsNullOrEmpty(SELF:_framework)
                    p := XSolution.FindProject(sProject, SELF:_framework)
                    // FindProject looks at the name only
                    IF p != NULL .AND. ! String.Equals(p:FileName, sProject, StringComparison.OrdinalIgnoreCase)
                        p := NULL
                    ENDIF
                ENDIF
                IF p == NULL
                    p := XSolution.FindProjectByFileName(sProject)
                ENDIF
                IF p != NULL
                    existing:Add(sProject)
                    SELF:_ReferencedProjects:Add(p)
                    OutputFile := p:ProjectNode:OutputFile
                    SELF:AddProjectOutput(sProject, OutputFile)
                ENDIF
            NEXT
            FOREACH sProject AS STRING IN existing
                SELF:_unprocessedProjectReferences:Remove(sProject)
            NEXT
            SELF:_clearTypeCache()
        ENDIF

#endregion

#region References TO other project systems
    METHOD AddStrangerProjectReference(Url AS STRING) AS LOGIC
        IF ! String.IsNullOrEmpty(Url)
            SELF:LogReferenceMessage("Add Foreign ProjectReference"+Url)
            IF ! SELF:_unprocessedStrangerProjectReferences:Contains(Url)
                SELF:_unprocessedStrangerProjectReferences:Add(Url)
                RETURN TRUE
            ENDIF
        ENDIF
        RETURN FALSE

    PRIVATE METHOD GetStrangerOutputDLL(sProject AS STRING, p AS Dynamic) AS STRING
        VAR OutputFile := ""
        TRY
            // p is the Community Toolkit Project object here
            OutputFile := p:GetAttributeAsync("TargetPath").Result
        CATCH Exception AS Exception
            XSettings.Exception(Exception)
        END TRY
        RETURN OutputFile


    METHOD RemoveStrangerProjectReference(Url AS STRING) AS LOGIC
        IF ! String.IsNullOrEmpty(Url)

            SELF:_clearTypeCache()
            IF SELF:_unprocessedStrangerProjectReferences:Contains(Url)
                SELF:LogReferenceMessage("RemoveStrangerProjectReference() "+Url)
                SELF:_unprocessedStrangerProjectReferences:Remove(Url)
                RETURN TRUE
            ENDIF
            IF SELF:_failedStrangerProjectReferences:Contains(Url)
                SELF:LogReferenceMessage("RemoveStrangerProjectReference() "+Url)
                SELF:_failedStrangerProjectReferences:Remove(Url)
                RETURN TRUE
            ENDIF

            SELF:RemoveProjectOutput(Url)
            var prj := XSettings.ShellLink.FindVsProject(Url)
            IF prj != NULL .AND. SELF:_StrangerProjects:Contains(prj)
                SELF:_StrangerProjects:Remove(prj)
                RETURN TRUE
            ENDIF
        ENDIF
        RETURN FALSE

    METHOD RefreshStrangerProjectDLLOutputFiles_Worker AS VOID
        FOREACH proj as Dynamic IN SELF:_StrangerProjects:ToArray()
            LOCAL sProjectURL := proj:FullPath AS STRING
            VAR mustAdd     := FALSE
            LOCAL outputFile  := SELF:GetStrangerOutputDLL(sProjectURL, proj) AS STRING
            IF SELF:_projectOutputDLLs:ContainsKey(sProjectURL)
                // when the output file name of the referenced project has changed
                // then remove the old name
                IF outputFile:ToLower() != SELF:_projectOutputDLLs:Item[sProjectURL]:ToLower()
                    SELF:LogReferenceMessage(i"DLL has been renamed to {outputFile} so remove the old DLL {SELF:_projectOutputDLLs:Item[sProjectURL]}")
                    SELF:_projectOutputDLLs:TryRemove(sProjectURL, OUT VAR _)
                    mustAdd := TRUE
                ENDIF
            ELSE
                mustAdd := TRUE
            ENDIF
            IF mustAdd
                SELF:AddStrangerProjectReference(sProjectURL)
            ENDIF
        NEXT
        RETURN


    PRIVATE METHOD RefreshStrangerProjectDLLOutputFiles() AS VOID
        // Check if any DLL has changed
        IF SELF:_StrangerProjects:Count > 0 .AND. ! XSettings.DisableForeignProjectReferences .and. SELF:RefCheckTimeOut
            SELF:LogReferenceMessage("--> RefreshStrangerProjectDLLOutputFiles() "+SELF:_StrangerProjects:Count():ToString())
            XSettings.RunInForeGroundThread ( { => SELF:RefreshStrangerProjectDLLOutputFiles_Worker() })
            SELF:LogReferenceMessage("<-- RefreshStrangerProjectDLLOutputFiles()")
        ENDIF

    METHOD ResolveUnprocessedStrangerReferences_Worker AS VOID
        LOCAL existing AS List<STRING>
        LOCAL OutputFile AS STRING
        SELF:LogReferenceMessage("ResolveUnprocessedStrangerReferences()" +_unprocessedStrangerProjectReferences:Count:ToString())
        existing := List<STRING>{}
        FOREACH sProject AS STRING IN SELF:_unprocessedStrangerProjectReferences:ToArray()
            VAR p := XSettings.ShellLink.FindVsProject(sProject)
            IF (p != NULL)
                SELF:_StrangerProjects:Add(p)
                OutputFile := SELF:GetStrangerOutputDLL(sProject, p)
                IF !String.IsNullOrEmpty(OutputFile)
                    SELF:AddProjectOutput(sProject, OutputFile)
                ELSE
                    IF ! SELF:_failedStrangerProjectReferences:Contains(sProject)
                        SELF:_failedStrangerProjectReferences:Add(sProject)
                    ENDIF
                ENDIF
                // Always remove the project, to prevent endless retries
                existing:Add(sProject)
            ENDIF
        NEXT
        FOREACH sProject AS STRING IN existing
            IF SELF:_unprocessedStrangerProjectReferences:Contains(sProject)
                SELF:_unprocessedStrangerProjectReferences:Remove(sProject)
            ENDIF
        NEXT
        SELF:ResolveUnprocessedAssemblyReferences()
    PRIVATE METHOD ResolveUnprocessedStrangerReferences() AS VOID
        IF SELF:_unprocessedStrangerProjectReferences:Count > 0 .AND. ! XSettings.DisableForeignProjectReferences
            XSettings.RunInForeGroundThread ( { => SELF:ResolveUnprocessedStrangerReferences_Worker() })

            SELF:_clearTypeCache()
        ENDIF

#endregion

#region 'Normal' Files
    // Mark the global usings as out of date. Deliberately cheap: this is called for every
    // file that gets written to the database, and rebuilding the lists means a query, so
    // the work is deferred until somebody actually reads them.
    METHOD InvalidateGlobalUsings() AS VOID
        // Deliberately cheap: this runs for every file written to the database.
        System.Threading.Interlocked.Increment(REF SELF:_globalUsingsVersion)

    // Rebuild the lists when they are out of date. Returns SELF so the properties can chain.
    PRIVATE METHOD EnsureGlobalUsings() AS XProject
        IF System.Threading.Volatile.Read(REF SELF:_globalUsingsBuilt) != SELF:_globalUsingsVersion
            BEGIN LOCK SELF:_globalUsingsGate
                // A reader that arrives while another thread is rebuilding blocks here
                // instead of reading the old lists, because the version is only marked as
                // built after the new lists have been published.
                IF SELF:_globalUsingsBuilt != SELF:_globalUsingsVersion
                    SELF:RefreshGlobalUsings()
                ENDIF
            END LOCK
        ENDIF
        RETURN SELF

    METHOD RefreshGlobalUsings() AS VOID
        BEGIN LOCK SELF:_globalUsingsGate
            // Capture the version before the query. Anything invalidated while the query
            // runs bumps it past this value, so the next reader rebuilds rather than
            // keeping a result that was already out of date when it was produced.
            VAR version := SELF:_globalUsingsVersion
            var usings := XDatabase.GetProjectGlobalUsings(SELF:Id)
            // Build into fresh lists and swap them in, so a reader iterating the old list
            // never sees it half emptied. The walker writes from several threads at once.
            var newUsings := List<STRING>{}
            var newStatics := List<STRING>{}
            foreach var item in usings
                if item:Attributes:HasFlag(Modifiers.Global)
                    if item:Attributes:HasFlag(Modifiers.Static)
                        SELF:AddUniqueUsing(newStatics, item:Namespace)

                    else
                        SELF:AddUniqueUsing(newUsings, item:Namespace)
                    endif
                endif
            next
            SELF:AddUniqueUsing(newUsings, "System")
            SELF:AddUniqueUsing(newUsings, "XSharp")
            SELF:_globalUsings       := newUsings
            SELF:_globalStaticUsing  := newStatics
            // Publish the lists first: a reader outside the lock decides on this value, so
            // it must never see it updated while the lists still point at the old content.
            System.Threading.Volatile.Write(REF SELF:_globalUsingsBuilt, version)
        END LOCK
    METHOD AddUniqueUsing(list as List<STRING>, name as string) AS VOID
        var old := list:Find( { x => x:ToUpper() == name:ToUpper()})
        if String.IsNullOrEmpty(old)
            list:Add(name)
        endif
        RETURN
    METHOD ZapFiles() AS VOID
        SELF:_SourceFilesDict:Clear()
        SELF:_OtherFilesDict:Clear()
        SELF:_GeneratedSourceFilesDict:Clear()
		
    METHOD AddFile(filePath AS STRING) AS LOGIC
        VAR type := XFileTypeHelpers.GetFileType(filePath)
        RETURN SELF:AddFile(filePath, type)
		
    METHOD AddGeneratedSourceFile(filePath AS STRING) AS LOGIC
        VAR type := XFileTypeHelpers.GetFileType(filePath)
        IF type == XFileType.SourceCode
            SELF:_GeneratedSourceFilesDict:Add(filePath)
            var xFile := XFile{filePath, SELF}
            XDatabase.Read(xFile)
            var walker := SourceWalker{xFile, TRUE}
            walker:Parse(FALSE)
            RETURN TRUE
        ENDIF
        RETURN FALSE

    // Pulls in any generated source files (such as a GlobalUsings.g.prg produced by the build)
    // that the project node knows about but that we have not parsed yet, parses them into the
    // database and invalidates the global usings cache so a subsequent lookup can see them.
    // Runs at most once per project instance; callers should retry their lookup afterwards.
    METHOD ProcessGeneratedSourceFiles() AS LOGIC
        IF SELF:_projectNode == NULL
            RETURN FALSE
        ENDIF
        // When the coniguration was changed we want to read the files from the new intermediate output path,
        // so we need to clear the list of generated source files
        var intermediateOutputPath := SELF:ProjectNode:IntermediateOutputPath
        if !String.Equals(intermediateOutputPath, SELF:_intermediateOutputPath,StringComparison.OrdinalIgnoreCase)
            foreach var file in SELF:_GeneratedSourceFilesDict:Keys:ToArray()
                XDatabase.DeleteFile(file)
            NEXT
            // trigger re-reading of the generated source files
            _GeneratedSourceFilesDict:Clear()
        endif
        var dt := File.GetLastWriteTime(SELF:FileName)
        IF dt <= SELF:_projectFileDateTime .and. SELF:_GeneratedSourceFilesDict:Keys:Count > 0
            RETURN FALSE
        ENDIF
        SELF:_intermediateOutputPath := intermediateOutputPath
        LOCAL added := FALSE AS LOGIC
        TRY
            VAR fileNames := SELF:_projectNode:GeneratedSourceFileNames
            IF fileNames != NULL
                FOREACH VAR fileName IN fileNames
                    IF ! SELF:_GeneratedSourceFilesDict:Keys:Contains(fileName)
                        IF SELF:AddGeneratedSourceFile(fileName)
                            added := TRUE
                        ENDIF
                    ENDIF
                NEXT
            ENDIF
        CATCH e AS Exception
            XSettings.Exception(e)
        END TRY
        _projectFileDateTime := dt
        IF added
            SELF:InvalidateGlobalUsings()
        ENDIF
        RETURN added
    METHOD AddFile(filePath AS STRING, type as XFileType ) AS LOGIC
        LOCAL xamlCodeBehindFile AS STRING
        SELF:WriteOutputMessage(i"AddFile {filePath}")
        // DO NOT read the file ID from the database here.
        // This is called during startup of the solution, we try to do as little as possible
        IF type == XFileType.SourceCode
            SELF:_SourceFilesDict:Add(filePath)
            var xFile := XFile{filePath, SELF}
            XDatabase.Read(xFile)
        ELSEIF type == XFileType.XAML
            VAR xFile := XFile{filePath, SELF}
            xamlCodeBehindFile := xFile:XamlCodeBehindFile
            SELF:_SourceFilesDict:Add(xamlCodeBehindFile)
            SELF:_OtherFilesDict:Add(filePath)
        ELSE
            SELF:_OtherFilesDict:Add(filePath)
            // A source file that is not compiled (BuildAction != Compile) must not show up in intellisense:
            // delete what an earlier parse stored. Only files that can have code: for the others (resources,
            // VO binaries, ...) there is nothing to delete but the row of the file itself, which the ModelWalker
            // then inserted and updated again, for every such file each time the solution opened.
            SWITCH XFileTypeHelpers.GetFileType(filePath)
            CASE XFileType.SourceCode
            CASE XFileType.PreprocessorOutput
            CASE XFileType.Header
            CASE XFileType.XAML
                XDatabase.DeleteFile(filePath)
            END SWITCH
        ENDIF
        IF SELF:Name != OrphanedFilesProject.OrphanName .and. XSolution.OrphanedFilesProject != NULL
            if filePath != XSolution.BuiltInFunctions
                var xFile := XSolution.OrphanedFilesProject:FindXFile(filePath)
                if xFile != NULL
                    XSolution.OrphanedFilesProject:RemoveFile(filePath)
                    xFile:Project := SELF
                ENDIF
            ENDIF
        ENDIF
        RETURN TRUE



    METHOD FindXFile(FullPath AS STRING) as XFile
        IF ! String.IsNullOrEmpty(FullPath)
            VAR File := SELF:_SourceFilesDict:Find(FullPath)
            IF File == NULL
                File := SELF:_GeneratedSourceFilesDict:Find(FullPath)
            ENDIF
            IF File == NULL
                File := SELF:_OtherFilesDict:Find(FullPath)
            ENDIF
            RETURN File
        ENDIF
        RETURN NULL


    METHOD RemoveFile(url AS STRING) AS VOID
        IF ! String.IsNullOrEmpty(url)
            SELF:WriteOutputMessage(i"RemoveFile {url}")
            IF SELF:_OtherFilesDict:Remove(url)
                VAR File := XFile{url, SELF}
                IF File:IsXaml
                    url := File:XamlCodeBehindFile
                ENDIF
            ENDIF
            SELF:_SourceFilesDict:Remove( url)
            SELF:_GeneratedSourceFilesDict:Remove( url)
            XDatabase.DeleteFile(url)
        ENDIF
#endregion

#region Lookup Types and Functions


    METHOD FindGlobalsInAssemblyReferences(name AS STRING, lLike := FALSE as LOGIC) AS IList<IXMemberSymbol>
        SELF:LogTypeMessage(i"FindGlobalsInAssemblyReferences {name} {lLike}")
        var dbresult := XDatabase.FindAssemblyGlobalOrDefine(name, SELF:DependentAssemblyList, lLike)
        var result := SELF:_MembersFromGlobalType(dbresult)
        SELF:LogTypeMessage(i"FindGlobalsInAssemblyReferences {name}, found {result.Count} occurences")
        RETURN result

    METHOD FindFunctionsInAssemblyReferences(name AS STRING, lLike := FALSE as LOGIC) AS IList<IXMemberSymbol>
        SELF:LogTypeMessage(i"FindFunctionsInAssemblyReferences {name} {lLike} ")
        var dbresult := XDatabase.FindAssemblyFunction(name, SELF:DependentAssemblyList, lLike)
        var result := SELF:_MembersFromGlobalType(dbresult)
        SELF:LogTypeMessage(i"FindFunctionsInAssemblyReferences {name}, found {result.Count} occurences")
        RETURN result


    PRIVATE METHOD _MembersFromGlobalType(dbresult as IList<XDbResult>) AS IList<IXMemberSymbol>
        VAR result := List<IXMemberSymbol>{}
        foreach var item in dbresult
            if _AssemblyDict:TryGetValue(item:IdAssembly, out var asm)
                IF asm:GlobalMembers:TryGetValue(item:MemberName, out var pem)

                    result:Add(pem)
                endif
            endif
        next
        RETURn result

    METHOD FindGlobalMembersLike(name AS STRING, lCurrentProject AS LOGIC) AS IList<IXMemberSymbol>
        SELF:LogTypeMessage(i"FindGlobalMembersLike {name} Current Project {lCurrentProject}")
        VAR result := List<IXMemberSymbol>{}
        var projList := ""
        if lCurrentProject
            projList := SELF:Id:ToString()
        ELSE
            projList := SELF:DependentProjectList
        ENDIF
        var dbresult := XDatabase.FindProjectGlobalOrDefineLike(name, projList)
        LOCAL xFile := null as XFile
        LOCAL cFile := "" AS STRING
        foreach element as XDbResult in dbresult
            if element:FileName != cFile
                xFile := XSolution.FindFile(element:FileName)
                cFile := element:FileName
            endif
            var xmember := XSourceMemberSymbol.FromDbResult(element, xFile)
            result:Add(xmember)
        next
        SELF:LogTypeMessage(i"FindGlobalMembersLike {name}, found {result.Count} occurences")
        RETURN result

    METHOD FindFunctionsLike(name AS STRING, lCurrentProject AS LOGIC) AS IList<IXMemberSymbol>
        SELF:LogTypeMessage(i"FindFunctionsLike {name} Current Project {lCurrentProject}")
        VAR result := List<IXMemberSymbol>{}
        var projList := ""
        if lCurrentProject
            projList := SELF:Id:ToString()
        ELSE
            projList := SELF:DependentProjectList
        ENDIF
        var dbresult := XDatabase.FindFunctionLike(name, projList)
        LOCAL xFile := NULL as XFile
        LOCAL cFile := "" AS STRING
        foreach element as XDbResult in dbresult
            if element:FileName != cFile
                xFile := XSolution.FindFile(element:FileName)
                cFile := element:FileName
            endif
            var xmember := XSourceMemberSymbol.FromDbResult(element, xFile)
            result:Add(xmember)
        next
        SELF:LogTypeMessage(i"FindFunctionsLike {name}, found {result.Count} occurences")
        RETURN result

    METHOD FindFunction(name AS STRING, lRecursive := TRUE AS LOGIC) AS IXMemberSymbol
        var members := SELF:FindFunctions(name, lRecursive)
        return members:FirstOrDefault()
    METHOD FindFunctions(name AS STRING, lRecursive := TRUE AS LOGIC) AS IList<IXMemberSymbol>
        // we look in the project references and assembly references
        // pass the list of ProjectIds and AssemblyIds to the database engine
        SELF:LogTypeMessage(ie"FindFunction {name} ")
        VAR projectIds    := SELF:Id:ToString()
        IF lRecursive
            projectIds    := SELF:DependentProjectList
        ENDIF
        VAR result := XDatabase.FindFunction(name, projectIds)
        VAR xmembers := SELF:GetGlobalMembers(result)
        SELF:LogTypeMessage(ie"FindFunction {name}, result {result:Count} ")
        if xmembers == null .or. xmembers:Count == 0
            SELF:ProcessGeneratedSourceFiles()
            xmembers := List<IXMemberSymbol>{}
            var usingStatics := SELF:GlobalStaticUsings
            foreach var  type in usingStatics
                var xtype :=  SELF:FindSystemType(type,null)
                if xtype != null
                    var members := xtype:Members:Where( { m => m:Name == name .and. m:IsStatic })
                    xmembers:AddRange(members)
                endif
            next
        endif
        SELF:LogTypeMessage(ie"FindFunction {name}, result {iif (xmembers.Count > 0, xmembers[0].FullName, \"not found\")} ")
        RETURN xmembers

    METHOD FindGlobalOrDefine(name AS STRING, lRecursive := TRUE AS LOGIC) AS IXMemberSymbol
        // we look in the project references and assembly references
        // pass the list of ProjectIds and AssemblyIds to the database engine
        SELF:LogTypeMessage(ie"FindGlobalOrDefine {name}")
        VAR projectIds    := SELF:Id:ToString()
        IF lRecursive
            projectIds    := SELF:DependentProjectList
        ENDIF
        VAR result := XDatabase.FindProjectGlobalOrDefine(name, projectIds)
        VAR xmember := SELF:GetGlobalMember(result)
        SELF:LogTypeMessage(ie"FindGlobalOrDefine {name}, result {iif (xmember != NULL, xmember.FullName, \"not found\")} ")
        RETURN xmember

    PRIVATE METHOD GetGlobalMember(result AS IList<XDbResult>) AS IXMemberSymbol
        var members := SELF:GetGlobalMembers(result)
        return iif(members?:Count() > 0, members[0], NULL)
    PRIVATE METHOD GetGlobalMembers(result AS IList<XDbResult>) AS List<IXMemberSymbol>
        IF result:Count > 0
            // Get the source code and parse it into a member
            // we know that it will be of the globals class
            // the global class that will be shared by the functions/globals will only
            // contain the members from the result collection
            LOCAL source AS STRING
            LOCAL File := NULL as XFile
            VAR members := List<XSourceMemberSymbol>{}
            source := ""
            FOREACH VAR element IN result
                VAR xFile    := SELF:FindXFile(element:FileName)
                IF xFile == NULL
                    xFile := XSolution.FindFullPath(element:FileName)
                ENDIF
                if (xFile != null)
                    File := xFile
                    VAR xmember := XSourceMemberSymbol.FromDbResult(element, xFile)
                    source += element:SourceCode+Environment.NewLine
                    members:Add(xmember)
                    if xmember:File != null
                        File := xmember:File
                    endif
                endif
            NEXT
            VAR walker := SourceWalker{File, FALSE}
            walker:Parse(source)
            // with the new parser a failed parse leaves the walker without entities (no old-lexer fallback);
            // the guards apply to the new parser only, so the option-off path is unchanged
            VAR newParser := walker:UsesNewParser()
            IF newParser .AND. (walker:EntityList == NULL .OR. walker:EntityList:Count == 0)
                RETURN NULL
            ENDIF
            VAR first := (XSourceMemberSymbol) walker:EntityList:First()
            IF newParser .AND. (first == NULL .OR. first:ParentType == NULL)
                RETURN NULL
            ENDIF
            VAR parentType := (XSourceTypeSymbol) first:ParentType
            VAR entities := List<XSourceMemberSymbol>{}
            FOR VAR i := 0 TO walker:EntityList:Count -1
                VAR entity := walker:EntityList[i]
                IF entity IS XSourceMemberSymbol VAR xsms
                    entities:Add(xsms)
                    IF i < result:Count
                        // copy location and xml comments
                        xsms:CopyValuesFrom(result[i])
                    ENDIF
                ENDIF
            NEXT
            parentType:SetMembers(entities)
            RETURN entities:ToList<IXMemberSymbol>()
        ENDIF
        RETURN NULL

    METHOD GetProjectTypesInNamespace(namespace AS STRING, usings AS IList<STRING>) AS IList<XSourceTypeSymbol>
        if namespace.EndsWith(".")
            namespace := namespace.Substring(0, namespace.Length-1)
        ENDIF
        VAR result := XDatabase.GetProjectTypesInNamespace(namespace, SELF:DependentProjectList )
        // convert the database objects to the SourceTypeSymbols
        return SELF:GetSourceTypes(result)


    METHOD GetAssemblyTypesInNamespaceLike(namespace AS STRING, usings AS IList<STRING>) AS IList<XPETypeSymbol>
        if namespace.EndsWith(".")
            namespace := namespace.Substring(0, namespace.Length-1)
        ENDIF
        var myUsings := usings.ToList()
        myUsings:Add(namespace)
        VAR result := XDatabase.GetAssemblyTypesInNamespace(namespace, SELF:DependentAssemblyList )
        // convert the database objects to the PeTypeSymbols
        result := SELF:FilterUsings(result, myUsings,"",false)
        RETURN SELF:GetPETypes(result)

    METHOD GetAssemblyTypesLike(startWith AS STRING, usings AS IList<STRING>) AS IList<XPETypeSymbol>
        VAR result := XDatabase.GetAssemblyTypesLike(startWith, SELF:DependentAssemblyList )
        // convert the database objects to the PeTypeSymbols
        result := SELF:FilterUsings(result, usings,startWith,true)
        RETURN SELF:GetPETypes(result)

    PRIVATE METHOD FindAssemblyById(IdAssembly as INT64) AS XAssembly

        if _AssemblyDict:ContainsKey(IdAssembly)
            RETURN _AssemblyDict[IdAssembly]
        ENDIF
        return NULL

    PRIVATE METHOD GetPETypes(found AS IList<XDbResult>) AS IList<XPETypeSymbol>
        LOCAL IdAssembly := -1 AS INT64
        LOCAL fullTypeName:= ""  AS STRING
        VAR result := List<XPETypeSymbol>{}
        LOCAL lastAsm := NULL as XAssembly
        FOREACH VAR element IN found
            // Skip types found in another project
            // we do not use the fullname because for generics that ends with <T> and not `1
            if String.IsNullOrEmpty(element:Namespace)
                fullTypeName := element:TypeName
            else
                fullTypeName := element:Namespace+"."+element:TypeName
            endif
            IF SELF:GetTypeFromCache(fullTypeName, OUT VAR peTypeFound)
                result:Add(peTypeFound)
                LOOP
            endif
            IdAssembly   := element:IdAssembly
            if (lastAsm == null .or. lastAsm:Id != IdAssembly)
                lastAsm := SELF:FindAssemblyById(IdAssembly)
            ENDIF
            if lastAsm != null .and. lastAsm:Types:ContainsKey(fullTypeName)
                var peType := lastAsm:Types[fullTypeName]
                result:Add(peType)
                IF SELF:_AssemblyTypeCache != NULL
                    IF !SELF:GetTypeFromCache(fullTypeName, OUT NULL)
                        SELF:_AssemblyTypeCache:Add(fullTypeName, peType)
                    endif
                ENDIF
            ENDIF
        NEXT
        RETURN result

    METHOD GetTypeFromCache(TypeName AS STRING, result OUT XPETypeSymbol) AS LOGIC
        result := NULL
        RETURN SELF:_AssemblyTypeCache != NULL .and. SELF:_AssemblyTypeCache:TryGetValue(TypeName, out result)

    METHOD FindSystemType(name AS STRING, usings AS IList<STRING>) AS XPETypeSymbol
        SELF:LogTypeMessage("FindSystemType() "+name)
        IF ! XSettings.DisableForeignProjectReferences
            SELF:RefreshStrangerProjectDLLOutputFiles()
        ENDIF

        SELF:ResolveReferences()
        SELF:ProcessGeneratedSourceFiles()
        IF SELF:GetTypeFromCache(name, out var peType)
            return peType
        endif
        // lookup the type in the Database now
        var result := XDatabase.GetAssemblyTypes(name, SELF:DependentAssemblyList)
        result     := SELF:FilterUsings(result, usings, name, FALSE)
        var peTypes := SELF:GetPETypes(result)
        LOCAL type as XPETypeSymbol
        type := peTypes:FirstOrDefault()
        IF type != NULL
            SELF:LogTypeMessage("FindSystemType() "+name+" found "+type:FullName)

        ELSE
            SELF:LogTypeMessage("FindSystemType() "+name+" not found ")
        ENDIF
        RETURN type

    PROPERTY AssemblyNamespaces AS IList<STRING>
        GET
            SELF:ResolveReferences()
            RETURN XDatabase.GetAssemblyNamespaces(SELF:DependentAssemblyList)
        END GET
    END PROPERTY


    METHOD GetCommentTasks() AS IList<XCommentTask>
        VAR Tasks := XDatabase.GetCommentTasks(SELF:Id:ToString())
        LOCAL oFile as XFile
        VAR result := List<XCommentTask>{}
        FOREACH VAR item IN Tasks
            IF oFile == NULL .OR. oFile:FullPath != item:FileName
                oFile := XFile{item:FileName, SELF}
            ENDIF
            VAR task := XCommentTask{}
            task:File := oFile
            task:Line := item:Line
            task:Column := item:Column
            task:Priority := item:Priority
            task:Comment := item:Comment
            result:Add(task)
        NEXT
        RETURN result


    PRIVATE METHOD AdjustUsings(TypeName REF STRING, usings AS IList<STRING>) AS IList<STRING>
        VAR pos := TypeName:LastIndexOf(".")
        VAR myUsings := HashSet<string>{StringComparer.OrdinalIgnoreCase}
        // when we have a fully qualified typename then add that to the start of the list
        IF pos > 0
            VAR ns   := TypeName:Substring(0,pos)
            myUsings:Add(ns)
            TypeName := TypeName:Substring(pos+1)
        ENDIF
        myUsings:Add(SELF:RootNamespace)
        myUsings:AddRange(usings)
        myUsings:AddRange(SELF:ImplicitNamespaces)
        myUsings:AddRange(SELF:GlobalUsings)
        RETURN myUsings:ToList()


    PRIVATE _lastFound := NULL AS IXTypeSymbol
    PRIVATE _lastName  := NULL AS STRING

    METHOD GetTypesLike( startWith AS STRING, usings AS IList<STRING>) AS IList<XSourceTypeSymbol>
        VAR result := XDatabase.GetProjectTypesLike(startWith, SELF:DependentProjectList)
        result := SELF:FilterUsings(result,usings,startWith,TRUE)
        RETURN SELF:GetSourceTypes(result)

    METHOD ClearCache(File as XFile) AS VOID
        IF SELF:_lastFound != NULL
            SELF:_lastFound := NULL
            SELF:_lastName  := NULL
        ENDIF

    METHOD FindType(TypeName as STRING, usings AS IList<STRING>) AS IXTypeSymbol
        LOCAL result as IXTypeSymbol
        local systemFirst as LOGIC
        SELF:ProcessGeneratedSourceFiles()
        TypeName := TypeName:GetSystemTypeName(ParseOptions:XSharpRuntime)
        if SELF:GetTypeFromCache(TypeName, OUT VAR peType)
            return peType
        ENDIF
        systemFirst := TypeName.StartsWith("XSharp." ) .or. TypeName.StartsWith("System.")
        if (systemFirst)
            result := SELF:FindSystemType(TypeName, usings)
            if result == NULL
                result := SELF:Lookup(TypeName, usings)
            endif

        else
            result := SELF:Lookup(TypeName, usings)
            if result == NULL
                result := SELF:FindSystemType(TypeName, usings)
            ENDIF
        endif
        RETURN result

    METHOD Lookup(TypeName AS STRING) AS IXTypeSymbol
        VAR usings := List<STRING>{}
        RETURN SELF:Lookup(TypeName, usings)

    METHOD Lookup(typeName AS STRING, usings AS IList<STRING>) AS IXTypeSymbol
        // lookup Type definition in this project and X# projects referenced by this project
        SELF:LogTypeMessage(i"Lookup {typeName}")
        VAR originalName := typeName
        IF originalName == _lastName .and. _lastFound != null && _lastFound.Name == typeName
            RETURN _lastFound
        ENDIF
        SELF:ProcessGeneratedSourceFiles()
        usings := SELF:AdjustUsings(REF typeName, usings)
        VAR pos := typeName:IndexOf('<')
        IF pos > 0
            typeName := typeName:Substring(0, pos)
        ENDIF
        VAR result  := XDatabase.GetProjectTypes(typeName, SELF:DependentProjectList)
        result      := SELF:FilterUsings(result,usings, typeName, FALSE)

        var tmp  := SELF:GetType(result)
        // RvdH make sure that the full typename matches if we are looking with a fully qualified type
        // So when looking for the Type Foo.SomeType (defined in an external assembly) we should not return
        // Bar.SomeType (defined in code).

        if tmp != null .and. originalName:Contains(".")
            if !tmp:NameEquals(originalName)
                tmp := NULL
            ENDIF
        endif
        _lastFound  := tmp
        _lastName   := originalName
        if _lastFound == null .and. originalName.IndexOf('.') > 0
            // Nested type?
            var elements := originalName:Split(<char>{'.'})
            var first := SELF:Lookup(elements.First(), usings)
            if first != NULL
                if elements.Length > 1
                    var mem := elements[1]
                    foreach var m in first.Members
                        if String.Equals(m.Name, mem, StringComparison.OrdinalIgnoreCase)
                            m.Resolve()
                            _lastFound := m.ResolvedType
                            return _lastFound
                        endif
                    next
                endif

                typeName := first:FullName + "." + typeName
                return SELF:Lookup(typeName, usings)
            endif
        endif
        SELF:LogTypeMessage(ie"Lookup {typeName}, result {iif(_lastFound != NULL, _lastFound.FullName, \"not found\" )} ")
        RETURN _lastFound


    METHOD FilterUsings(List AS IList<XDbResult> , usings AS IList<STRING>, TypeName AS STRING, partial AS LOGIC) AS IList<XDbResult>
        VAR result  := List<XDbResult>{}
        VAR emptyNs := List<XDbResult>{}
        VAR checkCase := SELF:ParseOptions:CaseSensitive
        usings := SELF:AdjustUsings(REF TypeName, usings)
        FOREACH VAR element IN List
            IF checkCase
                IF partial
                    IF !element:TypeName:StartsWith(TypeName)
                        LOOP
                    ENDIF
                ELSE
                    IF element:TypeName != TypeName
                        LOOP
                    ENDIF
                ENDIF
            ENDIF
            IF String.IsNullOrEmpty(element:Namespace)
                emptyNs:Add(element)
            ELSE
                FOREACH VAR using IN usings
                    // when we have USING System.IO we want to include types in System.IO and System.
                    // so we include when the USING starts with the namespace of the type
                    IF using:StartsWith(element:Namespace, StringComparison.OrdinalIgnoreCase)
                        result:Add(element)
                        EXIT
                    ENDIF
                NEXT
            ENDIF
        NEXT
        if result:Count == 0 .and. emptyNs:Count > 0
            result:AddRange(emptyNs)
        endif
        RETURN result

    /// <summary>Types built from the database by GetType (source text + parse), process wide; diagnostic of Find All References.</summary>
    STATIC PUBLIC DbTypeBuilds AS INT
    /// <summary>Stopwatch ticks spent in those builds (see <see cref="DbTypeBuilds"/>).</summary>
    STATIC PUBLIC DbTypeBuildTicks AS INT64

    PRIVATE METHOD GetType(found AS IList<XDbResult>) AS XSourceTypeSymbol
        if found:Count == 0
            RETURN NULL
        ENDIF
        // inside a search scope (Find All References) each request is built once
        VAR key := IIF(XTypeCacheScope.IsOpen, XTypeCacheScope.KeyOf(SELF:Id, found), NULL)
        IF key != NULL .AND. XTypeCacheScope.TryGet(key, OUT VAR cached)
            RETURN cached
        ENDIF
        VAR start := System.Diagnostics.Stopwatch.GetTimestamp()
        TRY
            VAR built := SELF:BuildTypeFromDatabase(found)
            IF key != NULL
                XTypeCacheScope.Add(key, built)
            ENDIF
            RETURN built
        FINALLY
            System.Threading.Interlocked.Increment(REF DbTypeBuilds)
            System.Threading.Interlocked.Add(REF DbTypeBuildTicks, System.Diagnostics.Stopwatch.GetTimestamp() - start)
        END TRY

    PRIVATE METHOD BuildTypeFromDatabase(found AS IList<XDbResult>) AS XSourceTypeSymbol
        LOCAL idProject := -1 AS INT64
        LOCAL fullTypeName:= ""  AS STRING
        LOCAL namespace := "" AS STRING
        LOCAL sTypeIds := ""  as STRING
        LOCAL aFiles   := XDictionary<INT64, XFile>{} AS XDictionary<INT64, XFile>
        LOCAL cXmlComment as STRING
        LOCAL projectIds as STRING
        local interfaces as STRING
        local baseTypeName as STRING
        LOCAL nTypeId as INT64
        LOCAL nProjectId as INT64
        LOCAL nTypes := 0 as INT
        SELF:ProcessGeneratedSourceFiles()
        projectIds := ","+self:DependentProjectList+","
        interfaces := ""
        FOREACH var element in found
            var Id := ","+element:IdProject.ToString()+","
            IF projectIds.IndexOf(Id) >= 0
                IF sTypeIds:Length > 0
                    sTypeIds += ", "
                ENDIF
                nTypes += 1
                nTypeId := element:IdType
                nProjectId := element:IdProject
                sTypeIds += element:IdType:ToString()
                if ! String.IsNullOrEmpty(element:XmlComments)
                    cXmlComment := element:XmlComments
                ENDIF
                var pos := element:SourceCode.ToLower().IndexOf("implements ")
                if pos > 0
                    interfaces += element:SourceCode:Substring(pos +10).Trim()+","
                endif
                if ! String.IsNullOrEmpty(element:BaseTypeName)
                    baseTypeName := element:BaseTypeName
                endif
            ENDIF
        NEXT
        IF sTypeIds:Length == 0
            RETURN NULL
        ENDIF
        interfaces := interfaces:Replace(";","")
        interfaces := interfaces:Replace("\r","")
        interfaces := interfaces:Replace("\n","")
        VAR aIF := interfaces.Split(<CHAR>{c','}, StringSplitOptions.RemoveEmptyEntries)
        //todo Collect interfaces from IMPLEMENTS clauses
        LOCAL members as IList<XDbResult>
        IF nTypes == 1
            members := XDatabase.GetMembers(nTypeId, nProjectId):ToArray()
        ELSE
            members  := XDatabase.GetMembers(sTypeIds):ToArray()
        ENDIF
        VAR oType   := found[0]
        var project := XSolution.FindProjectByFileName(oType:Project)
        if project == null
            RETURN NULL
        ENDIF
        VAR File    := project:GetFileById(oType:IdFile)
        IF File == null
            File := project:FindXFile(oType:FileName)
        ENDIF
        IF File == NULL
            RETURN NULL
        ENDIF
        VAR source  := XSourceTypeSymbol.GetTypeSource(oType, members, File)
        aFiles:Add(oType:IdFile, File)
        VAR walker        := SourceWalker{File, FALSE}
        walker:SaveToDisk := FALSE
        walker:Parse(source) // we are not interested in locals but we also do not want to update the database here
        var entities := walker:EntityList:Where({ e => e:Kind != Kind.Using })
        IF entities:Count() > 0
            namespace      := oType:Namespace
            fullTypeName   := oType:Namespace+"."+oType:TypeName
            idProject      := oType:IdProject
            VAR name       := oType:TypeName
            VAR xElement   := entities:First()
            LOCAL xtype AS XSourceTypeSymbol
            IF xElement IS XSourceTypeSymbol VAR xE
                xtype := xE
            ELSEIF xElement IS XSourceMemberSymbol VAR xE2
                xtype := (XSourceTypeSymbol) xE2:ParentType
            ENDIF
            IF xtype != NULL
                xtype:SetInterfaces(aIF)
                xtype:BaseTypeName    := baseTypeName
                xtype:CopyValuesFrom(oType)
                xtype:Namespace   := namespace
                xtype:ClassType   := (XDialect) oType:ClassType
                VAR xmembers := xtype:XMembers:ToArray()
                VAR dict := XDictionary<STRING, IList<XSourceMemberSymbol>>{}
                FOREACH m as XSourceMemberSymbol in xmembers
                    var key := m:Kind:ToString()+" "+m:Name
                    if ! dict:ContainsKey(key)
                        dict:Add(key, List<XSourceMemberSymbol>{})
                    ENDIF
                    dict[key]:Add(m)
                NEXT
                LOCAL i AS INT
                FOR i := 0 TO members:Count-1
                    LOCAL melement  := members[i] as XDbResult
                    var key := melement:Kind:ToString()+" "+melement:MemberName
                    if dict:ContainsKey(key)
                        var List := dict[key]
                        if List:Count > 0
                            var xmember := List:First()
                            if List:Count > 1
                                foreach var m in List
                                    if SELF:EqualSourceCode(m, melement)
                                        xmember := m
                                        exit
                                    endif
                                next
                            endif
                            LOCAL memberFile AS XFile
                            if aFiles:ContainsKey(melement:IdFile)
                                memberFile := aFiles[melement:IdFile]
                            ELSE
                                // the file belongs to the project of the type, not to the project that looks it up
                                memberFile := project:GetFileById(melement:IdFile)
                                IF memberFile == NULL
                                    memberFile := project:FindXFile(melement:FileName)
                                ENDIF
                                IF memberFile != NULL
                                    aFiles:Add(melement:IdFile, memberFile)
                                ENDIF
                            ENDIF
                            melement:UpdateLocation(xmember, memberFile)
                        ELSE
                            NOP
                        ENDIF
                    ELSE
                        NOP
                    ENDIF
                NEXT

                return xtype
            ENDIF

        ENDIF
        RETURN NULL

    PRIVATE METHOD EqualSourceCode(mlhs as XSourceMemberSymbol, mrhs as XDbResult) AS LOGIC
        if mlhs:SourceCode == mrhs:SourceCode
            return true
        endif
        if mlhs:Visibility != mrhs:Visibility
            return false
        endif
        var lhs := mlhs:SourceCode:ToLower()
        var rhs := mrhs:SourceCode:ToLower()
        if mlhs:Visibility == Modifiers.Hidden
            if lhs:StartsWith("private")
                lhs := lhs:Substring(7):Trim()
            elseif lhs:StartsWith("hidden")
                lhs := lhs:Substring(6):Trim()
            endif
        elseif mlhs:Visibility == Modifiers.Export
            if lhs:StartsWith("export")
                lhs := lhs:Substring(6):Trim()
            elseif lhs:StartsWith("public")
                lhs := lhs:Substring(6):Trim()
            endif
        endif
        if mrhs:Visibility == Modifiers.Hidden
            if rhs:StartsWith("private")
                rhs := rhs:Substring(7):Trim()
            elseif rhs:StartsWith("hidden")
                rhs := rhs:Substring(6):Trim()
            endif
        elseif mrhs:Visibility == Modifiers.Export
            if rhs:StartsWith("export")
                rhs := rhs:Substring(6):Trim()
            elseif rhs:StartsWith("public")
                rhs := rhs:Substring(6):Trim()
            endif
        endif
        return lhs == rhs


    PRIVATE METHOD GetSourceTypes(found AS IList<XDbResult>) AS IList<XSourceTypeSymbol>
        VAR result        := List<XSourceTypeSymbol>{}
        LOCAL idProject   := -1 AS INT64
        LOCAL fullTypeName:= ""  AS STRING
        FOREACH VAR element IN found
            // Skip types found in another project
            IF idProject != -1 .AND. element:IdProject != idProject
                LOOP
            ENDIF
            // skip types from different namespaces
            IF fullTypeName:Length > 0 .AND. fullTypeName != element:Namespace+"."+element:TypeName
                LOOP
            ENDIF
            VAR File       := XSolution.FindFullPath(element:FileName)
            if (File != null)
                File:Virtual   := TRUE
                File:Id        := element:IdFile
                VAR xtype := XSourceTypeSymbol{element, File}
                result:Add(xtype)
            endif
        NEXT
        RETURN result

    PRIVATE METHOD GetExtensionMethodsPerFile(List as IList<XDbResult>, oFile as XFile) AS IList<IXMemberSymbol>
        VAR entities := List<IXMemberSymbol>{}
        local sb as StringBuilder
        local sLastType := "" as STRING

        sb := StringBuilder{}
        FOREACH VAR element IN List
            if sLastType != element:TypeName
                if ! String.IsNullOrEmpty(sLastType)
                    sb:AppendLine("END CLASS")
                endif
                sb:AppendLine("PARTIAL STATIC CLASS "+element:TypeName)
                sLastType := element:TypeName
            endif
            sb:AppendLine(element:SourceCode)

        NEXT
        sb:AppendLine("END CLASS")
        VAR walker := SourceWalker{oFile, FALSE}
        walker:Parse(sb:ToString())
        if (walker:EntityList != null)
            foreach var entity in walker:EntityList
                if entity is XSourceMemberSymbol var sms
                    entities:Add(sms)
                endif
            next
        endif
        if entities:Count == List:Count .and. List:Count > 0
            // all elements come from the same file: look it up once
            var memberFile := XSolution.FindFile(List[0]:FileName)
            FOR var i := 0 to entities:Count-1
                var entity := (XSourceMemberSymbol) entities[i]
                var dbres  := List[i]
                dbres:UpdateLocation(entity, memberFile)
            next
        endif
        RETURN entities

    PRIVATE METHOD GetExtensionMethods(List as IList<XDbResult>) AS IList<IXMemberSymbol>
        VAR entities := List<IXMemberSymbol>{}
        var fileNames := List<String>{}
        if List:Count > 0
            foreach element as XDbResult in List
                if !fileNames:Contains(element:FileName)
                    fileNames:Add(element:FileName)
                endif
            next
            foreach var FileName in fileNames
                var entitiesPerFile := List<XDbResult>{}
                foreach element as XDbResult in List:ToArray()
                    if element:FileName == FileName
                        entitiesPerFile:Add(element)
                        List:Remove(element)
                    endif
                next
                var oFile := SELF:FindXFile(FileName)
                entities:AddRange(SELF:GetExtensionMethodsPerFile(entitiesPerFile, oFile))
            next
        endif
        return entities



    METHOD GetExtensions( TypeName AS STRING) AS IList<IXMemberSymbol>
        // inside a search scope each project and type is searched once: the search below checks every
        // assembly reference on disk (XAssembly.Refresh), for every candidate of a Find All References
        VAR key := IIF(XTypeCacheScope.IsOpen, SELF:Id:ToString() + "|" + TypeName, NULL)
        IF key != NULL .AND. XTypeCacheScope.TryGetExtensions(key, OUT VAR cached)
            RETURN cached
        ENDIF
        VAR found := SELF:FindExtensions(TypeName)
        IF key != NULL
            XTypeCacheScope.AddExtensions(key, found)
        ENDIF
        RETURN found

    PRIVATE METHOD FindExtensions( TypeName AS STRING) AS IList<IXMemberSymbol>
        local result := List<IXMemberSymbol>{} as List<IXMemberSymbol>
        local type as IXTypeSymbol
        local names as List<String>
        local usings as List<String>
        usings := List<String>{}
        names := List<String>{}
        names:Add(TypeName)
        type := SELF:FindType(TypeName, usings)
        if type != null
            foreach var ifname in type:Interfaces
                var iftype := SELF:FindType(ifname, usings)
                if iftype != null
                    names:Add(iftype:FullName)
                endif
            next
        endif
        foreach var name in names
            result:AddRange(SystemTypeController.LookForExtensions( name, SELF:_AssemblyReferences))
            var dbList := XDatabase.GetExtensionMethods(SELF:DependentProjectList, name)
            result:AddRange(SELF:GetExtensionMethods(dbList))
        next
        return result

    METHOD GetFileById(nId as INT64) as XFile
        VAR name := SELF:_SourceFilesDict:FindById(nId)
        IF name != NULL
            RETURN SELF:FindXFile(name)
        ENDIF
        RETURN NULL

    METHOD GetFilesOfType(type as XFileType, lRecursive as LOGIC) AS IList<string>
        LOCAL sProjectIds as STRING
        IF lRecursive
            sProjectIds := SELF:DependentProjectList
        ELSE
            sProjectIds := SELF:Id:ToString()
        ENDIF
        RETURN XDatabase.GetFilesOfType(type, sProjectIds)


#endregion

    METHOD UnLoad() AS VOID
        SELF:IsLoaded := FALSE
        SELF:LogReferenceMessage("UnLoad() "+SELF:FileName)
        FOREACH VAR asm IN SELF:_AssemblyReferences:ToArray()
            asm:RemoveProject(SELF)
        NEXT
        SELF:_AssemblyReferences:Clear()
        SystemTypeController.UnloadUnusedAssemblies()



    METHOD Walk() AS VOID
        IF XSettings.EnableParseLog
            SELF:WriteOutputMessage("Walk() ")
        ENDIF
        ModelWalker.AddProject(SELF)

    METHOD WalkFile(File as XFile, lNotify := FALSE AS LOGIC) AS VOID
        ModelWalker.FileWalk(File)
        IF FileWalkComplete != NULL .AND. lNotify
            SELF:FileWalkComplete(File)
        ENDIF

    PUBLIC DELEGATE OnFileWalkComplete(xFile as XFile) AS VOID

    PUBLIC DELEGATE OnProjectWalkComplete( XProject AS XProject ) AS VOID

#region Properties
    PROPERTY AssemblyReferences AS List<XAssembly>
        GET
            SELF:ResolveReferences()
            RETURN SELF:_AssemblyReferences
        END GET
    END PROPERTY

    PROPERTY AssemblyReferenceNames AS IList<String>
        GET
            var result := List<String>{}
            result:AddRange(SELF:_unprocessedAssemblyReferences)
            FOREACH var reference in SELF:_AssemblyReferences
                result:Add(reference:FileName)
            NEXT
            return result:ToArray()
        END GET
    END PROPERTY

    PRIVATE PROPERTY hasUnprocessedReferences AS LOGIC
        GET
            IF SELF:IsLoaded
                RETURN SELF:_unprocessedAssemblyReferences:Count + ;
                    SELF:_unprocessedProjectReferences:Count + ;
                    SELF:_unprocessedStrangerProjectReferences:Count > 0
            ENDIF
            RETURN FALSE
        END GET
    END PROPERTY

    PROPERTY IsLoaded AS LOGIC AUTO

    METHOD Rename(newName AS STRING) AS VOID
        VAR oldName := _name
        newName     := System.IO.Path.GetFileNameWithoutExtension(newName)
        _name       := newName
        XSolution.RenameProject(oldName, newName)
        RETURN

    PROPERTY Name AS STRING
        GET
            RETURN _name
        END GET
        INTERNAL SET
            _name := value
        END SET
    END PROPERTY
    PROPERTY NameId as STRING
        GET
            IF String.IsNullOrEmpty(_framework)
                RETURN _name
            ENDIF
            return _name+":"+_framework:ToLower()
        END GET

    END PROPERTY



    PRIVATE _prjNameSpaces AS IList<STRING>
    PRIVATE _lastNameSpaces := DateTime.MinValue AS DateTime
    PROPERTY ProjectNamespaces AS IList<STRING>
        GET
            if _prjNameSpaces != NULL .and. DateTime.Now:Subtract(_lastNameSpaces) < TimeSpan{0,0,10}
                return _prjNameSpaces
            ENDIF
            _prjNameSpaces := XDatabase.GetProjectNamespaces(SELF:DependentProjectList)
            _lastNameSpaces     :=  DateTime.Now
            return _prjNameSpaces
        END GET
    END PROPERTY

    PROPERTY AllNamespaces AS IList<STRING>
        GET
            IF _cachedAllNamespaces != NULL
                RETURN _cachedAllNamespaces
            ENDIF
            VAR result := SELF:ProjectNamespaces
            VAR asmNS  := SELF:AssemblyNamespaces
            IF result:Count > asmNS:Count
                FOREACH ns AS STRING IN asmNS
                    IF !result:Contains(ns)
                        result:Add(ns)
                    ENDIF
                NEXT
            ELSE
                FOREACH ns AS STRING IN result
                    IF !asmNS:Contains(ns)
                        asmNS:Add(ns)
                    ENDIF
                NEXT
                result := asmNS
            ENDIF
            FOREACH var ns in SELF:GlobalUsings
                if !result:Contains(ns)
                    result:Add(ns)
                endif
            NEXT
            _cachedAllNamespaces := result
            RETURN result
        END GET
    END PROPERTY

    PROPERTY AllUsingStatics as IList<String>
        GET
            IF _cachedUsingStatics != NULL
                RETURN _cachedUsingStatics
            ENDIF
            VAR statics := List<STRING>{}
            IF SELF:ProjectNode != NULL .AND. SELF:ProjectNode:ParseOptions:HasRuntime
                FOREACH asm AS XAssembly IN SELF:AssemblyReferences
                    VAR globalclass := asm:GlobalClassName
                    IF (! String.IsNullOrEmpty(globalclass))
                        statics:AddUnique(globalclass)
                    ENDIF
                NEXT
            ENDIF
            FOREACH var ns in SELF:GlobalStaticUsings
                if !statics:Contains(ns)
                    statics:Add(ns)
                endif
            NEXT
            _cachedUsingStatics := statics:ToArray()
            RETURN _cachedUsingStatics
        END GET
    END PROPERTY


    PROPERTY OtherFiles AS List<STRING> GET SELF:_OtherFilesDict:Keys:ToList()

    METHOD ResetParseOptions(newOptions AS XParseOptions) AS VOID
        SELF:_parseOptions := newOptions
        RETURN

    PROPERTY ParseOptions AS XParseOptions
        GET
            IF SELF:_parseOptions == NULL
                IF SELF:ProjectNode == NULL
                    SELF:_parseOptions := XParseOptions.Default
                ELSE
                    SELF:_parseOptions := SELF:ProjectNode:ParseOptions
                ENDIF
            ENDIF
            RETURN SELF:_parseOptions
        END GET
    END PROPERTY
    PROPERTY ProjectNode AS IXSharpProject GET SELF:_projectNode

    PROPERTY ReferencedProjects AS IList<XProject>
        GET
            SELF:ResolveUnprocessedProjectReferences()
            RETURN SELF:_ReferencedProjects.ToArray()
        END GET
    END PROPERTY

    PROPERTY SourceFiles AS List<STRING>
        GET
            RETURN SELF:_SourceFilesDict:Keys:ToList()
        END GET
    END PROPERTY

    PROPERTY StrangerProjects AS Object[]
        GET
            SELF:ResolveUnprocessedStrangerReferences()
            RETURN SELF:_StrangerProjects:ToArray()
        END GET
    END PROPERTY

    /// <summary>The referenced projects and their output DLLs (key = project file, value = output DLL).</summary>
    PROPERTY ProjectOutputs AS KeyValuePair<STRING, STRING>[]
        GET
            RETURN SELF:_projectOutputDLLs:ToArray()
        END GET
    END PROPERTY

#endregion

    PRIVATE METHOD WriteOutputMessage(message AS STRING) AS VOID
        XSettings.Information("XModel.Project "+SELF:Name+" "+message)

    CLASS XFileDictionary
        PROTECTED dict AS ConcurrentDictionary<STRING, INT64>
        PROTECTED prj as XProject
        CONSTRUCTOR(project as XProject)
            dict := ConcurrentDictionary<STRING, INT64>{StringComparer.OrdinalIgnoreCase}
            prj := project

        METHOD Clear() AS VOID
            SELF:dict:Clear()
        METHOD Add(FileName AS STRING) AS VOID
            IF !dict:ContainsKey(FileName)
                dict:TryAdd(FileName,-1)
            ENDIF

        METHOD Find(FileName AS STRING) as XFile
            IF dict:ContainsKey(FileName)
                VAR result := XFile{FileName, prj}
                XDatabase.Read(result)
                dict[FileName] := result:Id
                RETURN result
            ENDIF
            RETURN NULL

        METHOD FindById(nId as INT64) AS STRING
            FOREACH Var pair in dict
                IF pair:Value == nId
                    RETURN pair:Key
                ENDIF
            NEXT
            RETURN NULL

        METHOD Remove(FileName AS STRING) AS LOGIC
            IF dict:ContainsKey(FileName)
                RETURN dict:TryRemove(FileName, OUT VAR _)
            ENDIF
            RETURN FALSE
        PROPERTY Keys AS ICollection<STRING> GET dict:Keys
        METHOD first() as XFile
            if dict:Count > 0
                return SELF:Find(dict:Keys:First())
            endif
            return NULL
    END CLASS



END CLASS

