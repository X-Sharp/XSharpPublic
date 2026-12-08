//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System.Collections.Concurrent
USING System.Collections.ObjectModel
USING System.IO
using XSharp.Settings
USING LanguageService.CodeAnalysis.XSharp
USING STATIC XSharpModel.XFileTypeHelpers
NAMESPACE XSharpModel
    //DELEGATE FindMemberComparer (oElement AS XSourceEntity, nValue AS LONG ) AS LONG

    [DebuggerDisplay("{FullPath,nq}")];
        CLASS XFile
#region Fields
    PROPERTY Id             AS INT64          AUTO      GET INTERNAL SET
    PRIVATE _globalType 	AS XSourceTypeSymbol
    PRIVATE _type			AS XFileType
    PRIVATE _typeList		AS XDictionary<STRING, XSourceTypeSymbol>
    PRIVATE _entityList	    AS SynchronizedCollection<XSourceEntity>
    PRIVATE _lastEntity     as XSourceEntity
    PRIVATE _lastLine       as LONG
    PRIVATE _lastPos        as LONG
    PRIVATE _usings			AS SynchronizedCollection<XSourceUsing>
    PRIVATE _project        AS XProject
    PRIVATE _includeFiles  AS List<XInclude>
#endregion
    // Methods
    CONSTRUCTOR(fullPath AS STRING, project AS XProject)
        SUPER()
        //
        SELF:FullPath := fullPath
        SELF:LastChanged := System.DateTime.MinValue
        SELF:_type := GetFileType(fullPath)
        SELF:_project := project
        SELF:_usings		:= SynchronizedCollection<XSourceUsing>{}
        SELF:_includeFiles := List<XInclude>{}
        SELF:_entityList    := SynchronizedCollection<XSourceEntity>{}
        SELF:_typeList		:= XDictionary<STRING, XSourceTypeSymbol>{System.StringComparer.InvariantCultureIgnoreCase}
        SELF:Clear()
        IF SELF:HasCode
            SELF:_globalType	:= XSourceTypeSymbol.CreateGlobalType(SELF)
            SELF:_typeList:Add(SELF:_globalType:Name, SELF:_globalType)
        ENDIF

    PROPERTY IsBuiltInFunctions AS LOGIC GET String.Compare(SELF:FullPath, XSolution.BuiltInFunctions, true) == 0
    PROPERTY CommentTasks AS IList<XCommentTask> AUTO
    PROPERTY EntityList   AS IList<XSourceEntity>
        GET
            IF _entityList != null
                RETURN _entityList
            ENDIF
            RETURN List<XSourceEntity>{}
        END GET
    END PROPERTY
    /// <summary>
    /// A copy of the entities taken under the list's lock: never a half refilled list while SetTypes replaces them on
    /// another thread (an enumeration of EntityList itself is not synchronized).
    /// </summary>
    METHOD EntitiesSnapshot() AS XSourceEntity[]
        IF _entityList == NULL
            RETURN XSourceEntity[]{0}
        ENDIF
        BEGIN LOCK _entityList:SyncRoot
            VAR result := XSourceEntity[]{_entityList:Count}
            _entityList:CopyTo(result, 0)
            RETURN result
        END LOCK

    PROPERTY Dialect AS XDialect GET _project:Dialect
    PROPERTY Virtual AS LOGIC AUTO


    METHOD FirstMember() AS IXMemberSymbol
        IF (! SELF:HasCode)
            RETURN NULL
        ENDIF
        IF SELF:_typeList?:Count == 0
            RETURN NULL
        ENDIF
        VAR element := SELF:_typeList:FirstOrDefault()
        RETURN element:Value:Members:FirstOrDefault()
    ///
    /// <Summary>Find member in file based on 0 based line number</Summary>
    ///
    ///


    METHOD FindMemberAtRow(nLine AS LONG) AS XSourceEntity
        IF (_entityList == NULL_OBJECT)
            RETURN NULL_OBJECT
        ENDIF
        IF SELF:_lastEntity != NULL .and. SELF:_lastLine == nLine
            //WriteOutputMessage(i"FindMemberAtRow {nLine} {_lastEntity}")
            RETURN SELF:_lastEntity
        ENDIF
        var entities := SELF:_entityList:Where( { e => e:IncludesLine(nLine)})
        var result := entities:LastOrDefault()
        if result == null_object .and. _entityList:Count > 0
            var temp := _entityList:First()
            if nLine < temp:Range:StartLine
                result := temp
            else
                temp := _entityList:Last()
                if nLine > temp:Range:EndLine
                    result := temp
                endif
            endif
        endif
        SELF:_lastEntity := result
        SELF:_lastLine   := nLine
        SELF:_lastPos    := -1
        //WriteOutputMessage(i"FindMemberAtRow {nLine} {result}")
        return result

    ///
    /// <Summary>Find member in file based on 0 based position</Summary>
    ///
    ///

    METHOD FindMemberAtPosition(nPos AS LONG) AS XSourceEntity
        IF (_entityList == NULL_OBJECT)
            RETURN NULL_OBJECT
        ENDIF
        IF SELF:_lastEntity != NULL .and. nPos == SELF:_lastPos
            RETURN SELF:_lastEntity
        ENDIF

        var entities := SELF:_entityList:Where( { e => e:IncludesPosition(nPos)})
        var result := entities:LastOrDefault()
        if result == null_object .and. _entityList:Count > 0
            var temp := _entityList:First()
            if nPos < temp:Interval:Start
                result := temp
            else
                temp := _entityList:Last()
                if nPos > temp:Interval:Stop
                    result := temp
                endif
            endif
        endif
        SELF:_lastEntity := result
        SELF:_lastLine   := -1
        SELF:_lastPos    := nPos
        return result


    METHOD Clear() AS VOID
        SELF:_usings:Clear()
        SELF:_entityList:Clear()
        SELF:_lastEntity := NULL
        SELF:_typeList:Clear()

    METHOD SetTypes(types AS IDictionary<STRING, XSourceTypeSymbol>, usings AS IList<XSourceUsing>, ;
            aEntities AS IList<XSourceEntity>) AS VOID
        IF SELF:HasCode
            SELF:WriteOutputMessage("-->> SetTypes() "+ SELF:SourcePath)
            LOCAL globalType 	  AS XSourceTypeSymbol
            globalType := types:Values:Where( { x => XSourceTypeSymbol.IsGlobalType(x)} ).FirstOrDefault()
            // the entities are cleared and refilled under the list's lock, so EntitiesSnapshot sees them before or after
            BEGIN LOCK SELF:_entityList:SyncRoot
                SELF:Clear()
                SELF:_usings:AddRange(usings)
                SELF:_entityList:AddRange(aEntities)
            END LOCK
            SELF:_typeList:Append(types)
            IF globalType != NULL
                SELF:_globalType := globalType
            ENDIF
            SELF:WriteOutputMessage(String.Format("<<-- SetTypes() {0} (Types: {1}, Entities: {2})", SELF:SourcePath, _typeList:Count, SELF:_entityList:Count))
        ENDIF

    METHOD FindType(typeName AS STRING, nameSpace := "" AS STRING) AS IXTypeSymbol
        VAR usings := SELF:Usings:ToList()
        IF ! String.IsNullOrEmpty(nameSpace)
            usings:Add(nameSpace)
        ENDIF
        RETURN SELF:Project:FindType(typeName, usings)

    METHOD SaveToDatabase() AS VOID
        IF ! SELF:Virtual
            XDatabase.Update(SELF)
            SELF:Project:ClearCache(SELF)
            // Just mark them stale. This used to rebuild the project's global usings here,
            // which is a database query, for every single file written.
            SELF:Project:InvalidateGlobalUsings()
            IF ! SELF:Interactive
                SELF:Clear()
            ENDIF
        ENDIF
    METHOD NotifyClients as VOID
        IF ContentsChanged != NULL
            SELF:ContentsChanged()
        ENDIF
        RETURN

    METHOD Parse() AS VOID
        IF System.IO.File.Exists(SELF:FullPath)
            LOCAL cSource AS STRING
            cSource := System.IO.File.ReadAllText(SELF:FullPath)
            SELF:ParseContents(cSource)
        ENDIF

    /// <Summary>The file was renamed on disk: from now on this object (an open editor keeps it) stands for the new path.</Summary>
    METHOD Rename(newPath AS STRING) AS VOID
        SELF:FullPath := newPath
        XDatabase.Read(SELF)

    METHOD ParseContents(cSource := "" AS STRING) AS VOID
        //
        IF SELF:HasCode

            SELF:WriteOutputMessage("-->> ParseContents()")
            BEGIN USING VAR walker := SourceWalker{SELF}
                TRY
                    if String.IsNullOrEmpty(cSource)
                        walker:Parse(FALSE)
                    else
                        walker:Parse(cSource, FALSE)
                    endif

                CATCH exception AS System.Exception
                    XSettings.Exception(exception)
                END TRY
            END USING
            SELF:NotifyClients()
            SELF:WriteOutputMessage("<<-- ParseContents()")
        ENDIF

    METHOD WriteOutputMessage(message AS STRING) AS VOID
        XSettings.Information("XModel.File "+message)

#region Properties
        // Properties
    PROPERTY AllUsingStatics AS IList<STRING>
        GET
            IF (! SELF:HasCode)
                RETURN NULL
            ENDIF
            //WriteOutputMessage("-->> AllUsingStatics")
            VAR statics := List<STRING>{}
            foreach var us in SELF:_usings
                if us:IsStatic
                    statics:Add(us:Name)
                endif
            next
            IF SELF:Project != NULL
                statics:AddRange(SELF:Project:AllUsingStatics)
            ENDIF
            RETURN statics
        END GET
    END PROPERTY

    PROPERTY ContentHashCode AS DWORD
        GET
            IF ! SELF:HasCode .OR. SELF:_typeList == NULL
                RETURN 0
            ENDIF
            VAR hash := 0U
            TRY
                FOREACH VAR entity IN SELF:EntityList:ToArray()
                    BEGIN UNCHECKED
                        hash += (DWORD) entity:Prototype:GetHashCode()
                        hash += (DWORD) entity:Range:StartLine
                    END UNCHECKED
                NEXT
            CATCH
                NOP
            END TRY
            RETURN hash
        END GET
    END PROPERTY

    PROPERTY FullPath           AS STRING AUTO GET INTERNAL SET
    PROPERTY GlobalType         AS XSourceTypeSymbol GET SELF:_globalType
    PROPERTY HasCode            AS LOGIC GET SELF:IsSource .OR. SELF:IsXaml .OR. SELF:IsHeader
    PROPERTY HasParseErrors     AS LOGIC AUTO
    PROPERTY IncludeFiles       AS IList<XInclude> GET _includeFiles
    PROPERTY Interactive        AS LOGIC AUTO
    PROPERTY IsHeader           AS LOGIC GET SELF:_type == XFileType.Header
    PROPERTY IsSource           AS LOGIC GET SELF:_type == XFileType.SourceCode .or. SELF:_type == XFileType.PreprocessorOutput
    PROPERTY IsXaml             AS LOGIC GET SELF:_type == XFileType.XAML
    PROPERTY LastChanged        AS System.DateTime   AUTO GET INTERNAL SET
    PROPERTY Size               AS INT64              AUTO GET INTERNAL SET
    PROPERTY Name               AS STRING GET Path.GetFileNameWithoutExtension(SELF:FullPath)

    PROPERTY UpdatedOnDisk      AS LOGIC
        GET
            VAR fi                  := FileInfo{SELF:FullPath}
            RETURN SELF:LastChanged != fi:LastWriteTime .OR. SELF:Size != fi:Length
        END GET
    END PROPERTY


    PROPERTY Project AS XProject
        GET
            IF SELF:_project == NULL
                SELF:_project := XSolution.OrphanedFilesProject
                SELF:_project:AddFile(SELF:FullPath)
            ENDIF
            RETURN SELF:_project
        END GET
        SET
            SELF:_project := value
        END SET
    END PROPERTY

    PROPERTY SourcePath AS STRING
        GET
            IF (SELF:IsXaml)
                RETURN SELF:XamlCodeBehindFile
            ENDIF
            RETURN SELF:FullPath
        END GET
    END PROPERTY

    PROPERTY TypeList AS IDictionary<STRING, XSourceTypeSymbol>
        GET
            IF ! SELF:HasCode .OR. SELF:_typeList==NULL
                RETURN NULL
            ENDIF
            RETURN SELF:_typeList:ToReadOnlyDictionary()
        END GET
    END PROPERTY

    PROPERTY UsingObjects as IList<XSourceUsing>
        GET
            RETURN SELF:_usings
        END GET
    END PROPERTY
    PROPERTY Usings AS IList<STRING>
        GET
            IF ! SELF:HasCode .OR. _usings == NULL
                RETURN <STRING>{}
            ENDIF
            var result := List<STRING>{}
            foreach var u in SELF:_usings
                if ! u:Modifiers:HasFlag(Modifiers.Static)
                    result:Add(u:Name)
                endif
            next
            return result
        END GET
    END PROPERTY
    PROPERTY StaticUsings AS IList<STRING>
        GET
            IF ! SELF:HasCode .OR. _usings == NULL
                RETURN <STRING>{}
            ENDIF
            var result := List<STRING>{}
            foreach var u in SELF:_usings
                if u:Modifiers:HasFlag(Modifiers.Static)
                    result:Add(u:Name)
                endif
            next
            return result
        END GET
    END PROPERTY

    PROPERTY XamlCodeBehindFile AS STRING
        GET
            VAR projectNode := SELF:Project:ProjectNode
            var fn := Path.GetFileName(SELF:FullPath)
            fn := Path.ChangeExtension( fn, ".g.i.prg")
            return Path.Combine(projectNode:IntermediateOutputPath, fn)
        END GET
    END PROPERTY

    PROPERTY XFileType AS XFileType GET SELF:_type

    PUBLIC EVENT ContentsChanged AS Action
#endregion

END CLASS




