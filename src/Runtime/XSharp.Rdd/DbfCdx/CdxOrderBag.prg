//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.Globalization
USING System.Collections.Generic
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING System.Text
USING System.IO
USING System.Linq
USING System.Diagnostics
//#define CHECKVERSIONS

BEGIN NAMESPACE XSharp.RDD.CDX
    // Created on first attachment. Page caches and navigation stay with each bag.
    INTERNAL SEALED CLASS CdxStorage
        INTERNAL Stream AS XSharp.IO.DbStream
        INTERNAL PublishedGeneration AS INT64
        INTERNAL References := 1 AS INT
    END CLASS

    /// <include file="XSharp.RDD.Docs.xml" path="doc/CdxOrderBag/*" />
    [DebuggerDisplay("{FullPath,nq} {Tags.Count} tags")];
    INTERNAL SEALED PARTIAL CLASS CdxOrderBag INHERIT BaseIndex
#region constants
    INTERNAL CONST CDX_EXTENSION := ".CDX" AS STRING
    INTERNAL CONST MAX_TAGNAME_LEN := 10 AS LONG

#endregion
        PRIVATE  _newPageAllocated := FALSE AS LOGIC
        PRIVATE _stream AS XSharp.IO.DbStream
        PRIVATE _storage AS CdxStorage
        INTERNAL PROPERTY Generation AS INT64 GET SELF:_stream:Generation
        INTERNAL GenerationBeforeSave AS INT64
        INTERNAL PROPERTY IsPublished AS LOGIC GET SELF:Generation == SELF:_storage:PublishedGeneration
        PRIVATE _seenGeneration AS INT64
        INTERNAL PROPERTY _OpenInfo	AS DbOpenInfo => SELF:_oRdd:OpenInfo
        INTERNAL _PageList  AS CdxPageList
        INTERNAL PROPERTY Shared    AS LOGIC GET _OpenInfo:Shared
        INTERNAL PROPERTY ReadOnly  AS LOGIC GET _OpenInfo:ReadOnly
        INTERNAL _oRdd              AS DBFCDX
        INTERNAL _root              AS CdxFileHeader
        INTERNAL _tagList           AS CdxTagList
        INTERNAL CONST CDXPAGE_SIZE := 512 AS WORD

        //INTERNAL PROPERTY FileName AS STRING AUTO
        INTERNAL PROPERTY FullPath AS STRING AUTO
        INTERNAL PROPERTY Name AS STRING GET Path.GetFileNameWithoutExtension(FullPath)
        INTERNAL PROPERTY Length AS INT64 GET IIF(_rebuildScratch != NULL, _rebuildScratch:Length, _stream:Length)
        INTERNAL PROPERTY IsAttachedReader AS LOGIC AUTO GET PRIVATE SET
        INTERNAL PROPERTY Created AS LOGIC AUTO GET PRIVATE SET
        INTERNAL PROPERTY ClosedFile AS LOGIC AUTO GET PRIVATE SET
        INTERNAL PROPERTY IsPersistent AS LOGIC GET _stream != NULL .AND. _stream:IsPersistent
        INTERNAL PROPERTY Tags AS IList<CdxTag> GET IIF(_tagList == NULL, NULL, _tagList:Tags)
        INTERNAL PROPERTY TagList AS CdxTagList GET _tagList
        INTERNAL PROPERTY Structural AS LOGIC AUTO
        INTERNAL PROPERTY Root      AS CdxFileHeader GET _root
        INTERNAL METHOD RequireFileStream() AS FileStream
            IF !SELF:IsPersistent .AND. (!SELF:SavePages() .OR. !SELF:_stream:Persist())
                SELF:_oRdd:_dbfError(FException(), ERDD.CREATE_FILE, Gencode.EG_CREATE, "CdxOrderBag.RequireFileStream")
            ENDIF
            RETURN SELF:_stream:FileStream

        INTERNAL PROPERTY Handle AS IntPtr
            GET
                SELF:RequireFileStream()
                RETURN SELF:_stream:FileHandle
            END GET
        END PROPERTY

        INTERNAL CONSTRUCTOR(oRDD AS DBFCDX )
            SUPER( oRDD )
            SELF:_oRdd     := oRDD
            SELF:_PageList := CdxPageList{SELF}
            SELF:_useFoxLock := XSharp.RuntimeState.GetValue<LOGIC>(Set.FoxLock)

        #region RDD Overloads
            /// <inheritdoc />
        OVERRIDE METHOD OrderCondition(info AS DbOrderCondInfo) AS LOGIC
            // Handled at the RDD Level
            RETURN SELF:_oRdd:OrderCondition(info)

        INTERNAL STATIC METHOD GetIndexExtFromDbfExt(cDbfName AS STRING) AS STRING
            SWITCH System.IO.Path.GetExtension(cDbfName:ToLower())
            CASE ".vcx"         // Control Library
            CASE ".scx"         // Screen
            CASE ".pjx"         // Project
            CASE ".mnx"         // Menu
            CASE ".frx"         // Report
                RETURN ""
            CASE ".dbc"         // database container
                RETURN ".dcx"
            END SWITCH
            RETURN CDX_EXTENSION

        INTERNAL STATIC METHOD DefaultTagName(path AS STRING) AS STRING
            VAR name := Path.GetFileNameWithoutExtension(path)
            RETURN IIF(name:Length > MAX_TAGNAME_LEN, name:Substring(0, MAX_TAGNAME_LEN), name)

        INTERNAL METHOD ChangeDatabaseTag(name AS STRING, info AS DbOrderCreateInfo, journal AS DbCommitJournal) AS VOID
            SELF:_commitJournal := journal
            TRY
                // Keep even the last tag's stream open so the journal can undo a replacement.
                VAR old := SELF:_FindTagByName(name)
                IF old != NULL
                    SELF:_tagList:Remove(old)
                    IF SELF:_oRdd:CurrentOrder == old
                        SELF:_oRdd:_indexList:CurrentOrder := NULL
                    ENDIF
                ENDIF
                IF info == NULL
                    IF old == NULL .OR. !SELF:Flush()
                        THROW IOException{"Could not delete index " + name}
                    ENDIF
                    RETURN
                ENDIF
                info:BagName := SELF:FullPath
                IF !SELF:OrderCreate(info) .OR. !SELF:Flush()
                    THROW RuntimeState.LastRddError ?? IOException{"Could not create index " + name}
                ENDIF
                VAR created := SELF:_FindTagByName(name)
                IF created == NULL .OR. !created:IsOpen
                    THROW RuntimeState.LastRddError ?? IOException{"Could not open index " + name}
                ENDIF
                SELF:_oRdd:_indexList:CurrentOrder := created
            FINALLY
                SELF:_commitJournal := NULL
            END TRY
            RETURN

            /// <inheritdoc />
        OVERRIDE METHOD OrderCreate(info AS DbOrderCreateInfo) AS LOGIC
            LOCAL cTag AS STRING
            IF info:Order IS STRING VAR strOrder .and. ! String.IsNullOrWhiteSpace(strOrder)
                cTag := strOrder
                // Visual Objects truncates the name to 10 characters
                // FoxPro throws an error and so does Xbase++
                IF cTag:Length > MAX_TAGNAME_LEN
                    if RuntimeState.Dialect == XSharpDialect.VO .or. ;
                        RuntimeState.Dialect == XSharpDialect.Vulcan .or. ;
                        RuntimeState.Dialect == XSharpDialect.Harbour
                        cTag := cTag:Substring(0, MAX_TAGNAME_LEN)
                        info:Order := cTag
                    ELSE
                        SELF:_oRdd:_dbfError(Subcodes.ERDD_CREATE_ORDER,Gencode.EG_LIMIT,;
                            "DBFCDX.OrderCreate",i"Tag name '{cTag}' is too long. The maximum tag name length is {MAX_TAGNAME_LEN} characters",TRUE)
                    endif
                ENDIF
            ELSE
                // When we create the tag ourselves, then we'll always truncate it to 10 chars
                cTag := DefaultTagName(info:BagName)
                info:Order := cTag
            ENDIF
            IF String.IsNullOrEmpty(cTag)
                // Exception ?
                RETURN FALSE
            ENDIF
            VAR previous := SELF:_FindTagByName(cTag)
            IF previous != NULL .AND. previous:Candidate
                THROW Error{"Cannot replace key constraint tag " + cTag}
            ENDIF
            // DBFVFP must validate the expression before dropping the old tag.
            IF previous != NULL .AND. !(SELF:_oRdd IS DBFVFP)
                IF !SELF:RemoveForReplacement(previous)
                    RETURN FALSE
                ENDIF
                previous := NULL
            ENDIF
            VAR oTag := CdxTag{SELF}
            VAR lOk := oTag:Create(info, previous)
            IF lOk
                oTag := CdxTag{SELF, oTag:Header:PageNo, oTag:OrderName, oTag:Candidate, oTag:Custom}
                SELF:AddTag(oTag)
            ENDIF
            RETURN lOk

        INTERNAL METHOD RemoveForReplacement(tag AS CdxTag) AS LOGIC
            VAR last := SELF:_tagList:Tags:Count == 1
            IF last .AND. !SELF:IsPersistent
                SELF:CheckTemporaryPath(SELF:FullPath)
            ENDIF
            IF !SELF:Destroy(tag)
                RETURN FALSE
            ENDIF
            IF last
                IF !SELF:CreateBag(SELF:FullPath, SELF:ClosedFile)
                    RETURN FALSE
                ENDIF
                SELF:_oRdd:_indexList:_AddBag(SELF)
            ENDIF
            RETURN TRUE


        METHOD AddTag(oTag AS CdxTag) AS LOGIC
            _tagList:Add(oTag)
            RETURN TRUE

        METHOD Destroy(oParam AS CdxTag) AS LOGIC
            LOCAL found := FALSE AS LOGIC
            VAR aTags   := SELF:Tags:ToArray()
            FOREACH tag AS CdxTag IN aTags
                IF String.Compare(tag:OrderName, oParam:OrderName, TRUE) == 0
                    oParam := tag
                    found := TRUE
                    EXIT
                ENDIF
            NEXT
            IF found
                // rewrite the taglist
                SELF:_tagList:Remove(oParam)
                IF SELF:_oRdd:CurrentOrder == oParam
                    SELF:_oRdd:_indexList:CurrentOrder := NULL
                ENDIF
                // We do not Delete the pages from the tag. Comix also does not do that
                IF SELF:_tagList:Tags:Count == 0
                    LOCAL cFileName := SELF:FullPath AS STRING
                    IF !SELF:_oRdd:_indexList:_CloseBag(SELF, TRUE)
                        RETURN FALSE
                    ENDIF
                    IF SELF:ClosedFile
                        FErase(cFileName)
                    ENDIF
                ENDIF
            ENDIF
            RETURN found

            /// <inheritdoc />
        OVERRIDE METHOD OrderDestroy(info AS DbOrderInfo) AS LOGIC
            // Handled at the RDD Level
            RETURN SELF:_oRdd:OrderDestroy(info)
            /// <inheritdoc />
        OVERRIDE METHOD OrderInfo(nOrdinal AS DWORD, info AS DbOrderInfo) AS OBJECT
            // Handled at the RDD Level
            RETURN SELF:_oRdd:OrderInfo(nOrdinal, info)
            /// <inheritdoc />
        OVERRIDE METHOD OrderListAdd(info AS DbOrderInfo) AS LOGIC
            // Handled at the RDD Level
            RETURN SELF:_oRdd:OrderListAdd(info)
            /// <inheritdoc />
        OVERRIDE METHOD OrderListDelete(info AS DbOrderInfo) AS LOGIC
            // Handled at the RDD Level
            RETURN SELF:_oRdd:OrderListDelete(info)
            /// <inheritdoc />
        OVERRIDE METHOD OrderListFocus(info AS DbOrderInfo) AS LOGIC
            // Handled at the RDD Level
            RETURN SELF:_oRdd:OrderListFocus(info)
        /// <inheritdoc />

        OVERRIDE METHOD OrderListRebuild( ) AS LOGIC
            LOCAL aTags AS CdxTag[]
            LOCAL cBagName AS STRING
            LOCAL lOk AS LOGIC
            aTags := SELF:_tagList:Tags:ToArray()
            cBagName := SELF:FullPath
            IF !SELF:IsPersistent
                SELF:CheckTemporaryPath(cBagName)
            ENDIF
            lOk := SELF:Close()
            IF lOk
                IF SELF:ClosedFile
                    FErase(cBagName)
                ENDIF
                lOk := SELF:CreateBag(cBagName, SELF:ClosedFile)
            ENDIF
            IF lOk
                FOREACH oTag AS CdxTag IN aTags
                    lOk := oTag:Rebuild() .AND. SELF:AddTag(oTag)
                    IF ! lOk
                        EXIT
                    ENDIF
                NEXT
            ENDIF
            RETURN SELF:GoCold() .AND. lOk


            /// <inheritdoc />
        OVERRIDE METHOD Seek(info AS DbSeekInfo) AS LOGIC
            RETURN SELF:_oRdd:Seek(info)
            /// <inheritdoc />
        OVERRIDE PROPERTY Found AS LOGIC GET SELF:_oRdd:Found
        #endregion

        #region Open and Close etc
        PRIVATE METHOD CheckTemporaryPath(fileName AS STRING) AS VOID
            IF System.IO.File.Exists(fileName) .OR. Directory.Exists(fileName) .OR. ;
               String.Equals(SELF:_oRdd:MemoStream?:FileName, fileName, StringComparison.OrdinalIgnoreCase)
                SELF:_oRdd:_dbfError(ERDD.CREATE_FILE, Gencode.EG_CREATE, "CdxOrderBag.CreateBag", fileName)
            ENDIF
            RETURN

        METHOD CreateBag(cBagName AS STRING, keepFile := FALSE AS LOGIC) AS LOGIC
            LOCAL cPath     AS STRING
            LOCAL cFullName AS STRING
            LOCAL cDbf      AS STRING
            cFullName := cBagName
            cDbf      := SELF:_oRdd:FileName
            VAR cExt  := GetIndexExtFromDbfExt(cDbf)
            IF String.IsNullOrEmpty(cFullName)
                cFullName := Path.ChangeExtension(cDbf, cExt)
            ELSEIF String.IsNullOrEmpty(Path.GetExtension(cFullName))
                cFullName := Path.ChangeExtension(cFullName, cExt)
            ELSEIF String.Compare(cDbf, cFullName, TRUE) == 0
                 cFullName := Path.ChangeExtension(cFullName, cExt)
            ENDIF
            cPath := Path.GetDirectoryName(cFullName)
            IF String.IsNullOrEmpty(cPath)
                cPath := Path.GetDirectoryName(cDbf)
                cFullName := Path.Combine(cPath, cFullName)
            ENDIF
            SELF:_PageList:Clear()
            SELF:Created := FALSE
            IF SELF:_oRdd IS DBFVFP VAR fox .AND. fox:IsTemporaryIndex(cFullName)
                SELF:CheckTemporaryPath(cFullName)
                SELF:_stream := XSharp.IO.DbStream{cFullName}
                SELF:FullPath := SELF:_stream:FileName
                IF keepFile
                    SELF:RequireFileStream()
                ENDIF
            ELSEIF File(cFullName)
                RETURN SELF:Open(DbOrderInfo{}{BagName := FPathName()})
            ELSEIF !SELF:AttachFile(FCreate(cFullName))
                RETURN FALSE
            ENDIF
            SELF:Created := TRUE
            RETURN SELF:InitializeEmptyBag()

        PRIVATE METHOD InitializeEmptyBag() AS LOGIC
            _root   := CdxFileHeader{SELF}
            _root:Initialize()
            _PageList:Add(_root)
            IF !SELF:Write(_root)
                RETURN FALSE
            ENDIF
            // taglist page
            VAR buffer := SELF:AllocBuffer()
            _tagList := CdxTagList{SELF,  _root:RootPage, buffer, _root:KeySize}
            _tagList:InitBlank(NULL)
            RETURN SELF:Write(_tagList)

        METHOD _FindTagByName(cName AS STRING) AS CdxTag
            IF SELF:Tags != NULL
                FOREACH oTag AS CdxTag IN SELF:Tags
                    IF String.Compare(oTag:OrderName, cName,TRUE) == 0
                        RETURN oTag
                    ENDIF
                NEXT
            ENDIF
            RETURN NULL


        METHOD Close() AS LOGIC
            IF SELF:IsAttachedReader
                RETURN SELF:CloseStream()
            ENDIF
            LOCAL lOk := TRUE AS LOGIC
            TRY
                FOREACH VAR tag IN SELF:Tags
                    lOk := tag:Close() .AND. lOk
                NEXT
                lOk := SELF:_PageList:Flush(FALSE) .AND. lOk
            FINALLY
                lOk := SELF:CloseStream() .AND. lOk
            END TRY
            RETURN lOk

        INTERNAL METHOD CloseStream() AS LOGIC
            VAR keepOpen := FALSE
            IF SELF:_storage != NULL
                SELF:_storage:References -= 1
                keepOpen := SELF:_storage:References > 0
                SELF:_storage := NULL
            ENDIF
            SELF:ClosedFile := SELF:IsPersistent .AND. !keepOpen
            VAR stream := SELF:_stream
            SELF:_stream := NULL
            RETURN keepOpen .OR. stream == NULL .OR. stream:SafeClose()

        INTERNAL METHOD AttachIndexStorage(source AS CdxOrderBag) AS LOGIC
            SELF:Structural := source:Structural
            SELF:IsAttachedReader := TRUE
            SELF:FullPath := source:FullPath
            source:_storage ??= CdxStorage{}{Stream := source:_stream}
            SELF:_storage := source:_storage
            SELF:_stream := SELF:_storage:Stream
            // Only a standalone writer can establish a fresh baseline after a flush.
            IF !source:IsAttachedReader .AND. SELF:_storage:References == 1
                SELF:_storage:PublishedGeneration := SELF:Generation
            ENDIF
            SELF:_storage:References += 1
            SELF:_seenGeneration := SELF:_storage:PublishedGeneration
            SELF:CheckIndexGeneration()
            RETURN SELF:LoadTags()

        // Publish only after a successful record save, transaction write or journal restore.
        INTERNAL METHOD PublishIndexGeneration() AS VOID
            IF SELF:_storage != NULL
                SELF:_storage:PublishedGeneration := SELF:Generation
            ENDIF
            RETURN

        INTERNAL METHOD CheckIndexGeneration() AS VOID
            VAR published := SELF:_storage:PublishedGeneration
            IF SELF:Generation != published
                SELF:_oRdd:_dbfError(ERDD.READ, Gencode.EG_READ, "CdxOrderBag.CheckIndexGeneration", SELF:FullPath)
            ENDIF
            IF !SELF:IsAttachedReader
                RETURN
            ENDIF
            TRY
                IF SELF:_seenGeneration != published
                    SELF:RefreshFromCurrentStorage(TRUE)
                    SELF:_seenGeneration := published
                ENDIF
                // A cached empty scope can stop navigation before the first SLock.
                IF DbTransactionManager.CurrentLevel > 0
                    SELF:RefreshOverlay()
                ENDIF
            CATCH ex AS Exception
                SELF:_oRdd:_dbfError(ex, ERDD.READ, Gencode.EG_READ, "CdxOrderBag.CheckIndexGeneration")
            END TRY
            RETURN


        INTERNAL METHOD Open(info AS DbOrderInfo) AS LOGIC
            // Filename may have path or not
            // When the filename does not have a path then we look in the path of the DBF
            LOCAL cPath     AS STRING
            LOCAL cFileName AS STRING
            LOCAL cFullName AS STRING
            IF info == NULL
                RETURN FALSE
            ENDIF
            cFullName := cFileName := info:BagName
            IF String.IsNullOrEmpty(Path.GetExtension(cFullName))
                VAR cExt  := GetIndexExtFromDbfExt(cFullName)
                cFullName := Path.ChangeExtension(cFullName, cExt)
            ENDIF
            cPath := Path.GetDirectoryName(cFullName)
            IF String.IsNullOrEmpty(cPath)
                cPath := SELF:_oRdd:FileName
                cPath := Path.GetDirectoryName(cPath)
                cFullName := Path.Combine(cPath, cFileName)
            ENDIF
            IF !File(cFullName)
                RETURN FALSE
            ENDIF
            // Adjust Filename to handle 8 char DOS names
            RETURN SELF:AttachFile(FOpen(cFullName, _OpenInfo:FileMode)) .AND. SELF:LoadTags()

        PRIVATE METHOD AttachFile(handle AS IntPtr) AS LOGIC
            IF handle == F_ERROR
                RETURN FALSE
            ENDIF
            TRY
                SELF:_stream := XSharp.IO.DbStream{handle}
                SELF:FullPath := SELF:_stream:FileName
                RETURN TRUE
            CATCH
                FClose(handle)
                THROW
            END TRY

        INTERNAL METHOD LoadTags() AS LOGIC
            SELF:_PageList:Clear()
            _root := CdxFileHeader{SELF}
            LOCAL page := NULL AS CdxPage
            IF SELF:Length >= _root:Buffer:Length .AND. _root:Read()
                SELF:SetPage(_root)
                page := SELF:GetPage(_root:RootPage, _root:KeySize, NULL)
            ENDIF
            IF page == NULL
                SELF:_oRdd:_dbfError(ERDD.CORRUPT_HEADER, Gencode.EG_CORRUPTION, "CdxOrderBag.LoadTags", SELF:FullPath)
                RETURN FALSE
            ENDIF
            _tagList := CdxTagList{SELF,  page, _root:KeySize}
            SELF:SetPage(_tagList)
            _tagList:ReadTags()
            RETURN SELF:Tags:All({tag => tag:IsOpen})
        #endregion


         METHOD MatchesFileName(cFileName AS STRING) AS LOGIC
            VAR cExt := Path.GetExtension(cFileName)
            IF String.IsNullOrEmpty(cExt)
                cFileName := Path.ChangeExtension(cFileName, CDX_EXTENSION)
            ENDIF
            IF String.Compare(SELF:FullPath, cFileName, TRUE) == 0
                RETURN TRUE
            ENDIF
            VAR cPath := Path.GetDirectoryName(cFileName)
            IF String.IsNullOrEmpty(cPath)
                IF String.Compare(Path.GetFileName(FullPath), cFileName, TRUE) == 0
                    RETURN TRUE
                ENDIF
            ENDIF
            RETURN FALSE


         OVERRIDE METHOD Flush() AS LOGIC
            IF SELF:IsAttachedReader
                RETURN TRUE
            ENDIF
            LOCAL lOk AS LOGIC
            // Process all tags even if one fails
            lOk := TRUE
            FOREACH tag AS CdxTag IN SELF:Tags
                IF ! tag:Flush()
                    lOk := FALSE
                ENDIF
            NEXT
            lOk := SELF:SavePages() .and. lOk
            IF SELF:GetActiveTxnOverlay(FALSE) != NULL
                RETURN lOk
            ENDIF
            IF SELF:_rebuildScratch == NULL
                _stream:Flush(XSharp.RuntimeState.GetValue<LOGIC>(Set.HardCommit))
            ENDIF
            RETURN lOk

         INTERNAL METHOD SavePages() AS LOGIC
            RETURN SELF:IsAttachedReader .OR. SELF:_PageList:Flush(TRUE)

         METHOD GoCold() AS LOGIC
            LOCAL lOk AS LOGIC
            // Process all tags even if one fails
            lOk := TRUE
            FOREACH tag AS CdxTag IN SELF:Tags
                IF ! tag:GoCold()
                    lOk := FALSE
                ENDIF
            NEXT
            RETURN lOk

        METHOD GoHot() AS LOGIC
            LOCAL lOk AS LOGIC
            // Process all tags even if one fails
            lOk := TRUE
            FOREACH VAR tag IN SELF:Tags
                IF ! tag:GoHot()
                    lOk := FALSE
                ENDIF
            NEXT
            RETURN lOk

        METHOD FindFreePage() AS DWORD
            LOCAL nPage AS DWORD
            LOCAL nNext AS DWORD
            IF CdxPage.PageIsValid(SELF:_root:FreeList)
                nPage := SELF:_root:FreeList
                VAR oPage := SELF:_PageList:GetPage(nPage, 0, NULL)
                IF oPage IS CdxTreePage VAR tPage
                    nNext := tPage:LeftPtr
                    IF !CdxPage.PageIsValid(nNext)
                        nNext := 0
                    ENDIF
                    SELF:_root:FreeList := nNext
                    SELF:_root:Write()
                ENDIF
                SELF:_PageList:Delete(nPage)
            ELSE
                VAR overlay := SELF:GetActiveTxnOverlay(TRUE)
                IF overlay != NULL
                    nPage := SELF:AllocateOverlayPage(overlay)
                ELSE
                    IF SELF:Length >= Int32.MaxValue
                        var cMessage := "Maximum file size of 2 Gb for CDX file exceeded"
                        DebOut32(cMessage)
                        throw IOException{cMessage}
                    ENDIF
                    nPage   := (DWORD) SELF:Length
                    _newPageAllocated := TRUE
                ENDIF
            ENDIF
            RETURN nPage

         METHOD AddFreePage(oPage AS CdxTreePage) AS LOGIC
            VAR nPage := oPage:PageNo
            oPage:Clear()
            oPage:LeftPtr   := SELF:_root:FreeList
            oPage:RightPtr  := 0
            oPage:Write()
            SELF:_root:FreeList := nPage
            SELF:_root:Write()
            SELF:_PageList:Delete(nPage)
            RETURN TRUE

        METHOD AllocBuffer(nSize := 1 AS LONG)  AS BYTE[]
            RETURN BYTE[]{CDXPAGE_SIZE *nSize}

        METHOD Read(nPage AS DWORD, buffer AS BYTE[]) AS LOGIC
            SELF:ThrowIfNeedsLock()
            IF SELF:_rebuildScratch != NULL
                RETURN SELF:_rebuildScratch:SafeReadAt(nPage, buffer, buffer:Length)
            ENDIF
            VAR overlay := SELF:GetActiveTxnOverlay(FALSE)
            IF overlay != NULL
                RETURN overlay:TryRead(nPage, buffer, SELF:_stream:FileStream)
            ENDIF
            RETURN SELF:_stream:SafeReadAt(nPage, buffer, buffer:Length)

        METHOD Read(oPage AS CdxPage) AS LOGIC
            IF SELF:_root != NULL
                oPage:Generation := SELF:_root:RootVersion
            ENDIF
            RETURN SELF:Read(oPage:PageNo, oPage:Buffer)

        METHOD Write(oPage AS CdxPage) AS LOGIC
            IF SELF:IsAttachedReader
                SELF:_oRdd:_dbfError(ERDD.READONLY, Gencode.EG_READONLY, "CdxOrderBag.Write")
                RETURN FALSE
            ENDIF
            LOCAL isOk AS LOGIC
#ifdef CHECKVERSIONS
            SELF:_PageList:CheckVersion(SELF:Root:RootVersion)
#endif
            IF oPage:PageNo == MISSING_PAGE
                // A failed spill must not reserve an offset that another page can reuse.
                IF SELF:_stream != NULL .AND. !SELF:IsPersistent .AND. !CdxPage.PageIsValid(SELF:_root:FreeList) .AND. ;
                    !SELF:_stream:SafeEnsureCapacity(SELF:Length + oPage:Buffer:Length)
                    SELF:_oRdd:_dbfError(FException(), ERDD.CREATE_FILE, Gencode.EG_CREATE, "CdxOrderBag.Write")
                    RETURN FALSE
                ENDIF
                oPage:PageNo := SELF:FindFreePage()
                oPage:IsHot  := TRUE
                SELF:_PageList:SetPage(oPage:PageNo, oPage)
            ENDIF
            if oPage:PageNo < 0
                var cMessage := i"Trying to write to negative pageno {oPage:PageNo} in CDX"
                DebOut32(cMessage)
                THROW IOException{cMessage}
            ENDIF
            IF oPage:IsHot
                IF SELF:_rebuildScratch != NULL
                    RETURN SELF:_rebuildScratch:SafeWriteAt(oPage:PageNo, oPage:Buffer, oPage:Buffer:Length)
                ENDIF
                VAR overlay := SELF:GetActiveTxnOverlay(TRUE)
                IF overlay != NULL
                    isOk := SELF:WriteOverlayPage(overlay, oPage)
                ELSE
                    SELF:_commitJournal?:Capture(SELF:_stream:FileStream, oPage:PageNo, oPage:Buffer:Length)
                    isOk := SELF:_stream:SafeWriteAt(oPage:PageNo, oPage:Buffer, oPage:Buffer:Length)
                    IF !isOk
                        IF SELF:_commitJournal != NULL
                            THROW IOException{"Failed to write CDX page: " + SELF:FullPath}
                        ENDIF
                        IF SELF:_oRdd IS DBFVFP VAR fox .AND. fox:IsTemporaryIndex(SELF:FullPath)
                            SELF:_oRdd:_dbfError(FException(), ERDD.WRITE, Gencode.EG_WRITE, "CdxOrderBag.Write")
                        ENDIF
                    ENDIF
                ENDIF
            ELSE
                isOk := TRUE
            ENDIF
            RETURN isOk



        METHOD GetPage(nPage AS DWORD, nKeyLen AS WORD,tag AS CdxTag) AS CdxPage
           IF nPage == MISSING_PAGE
                RETURN NULL
           ENDIF
           VAR page := SELF:_PageList:GetPage(nPage, nKeyLen,tag)
           IF page != NULL
                SELF:SetPage( page)
           ENDIF
           RETURN page

         METHOD SetPage(page AS CdxPage) AS VOID
            SELF:_PageList:SetPage(page:PageNo, page)
#ifdef CHECKVERSIONS
            page:Generation := SELF:Root:RootVersion
#endif

        #region properties

        PROPERTY Count AS LONG GET SELF:Tags:Count
        PROPERTY BagHasChanged AS LOGIC
            GET
                LOCAL nVersion AS DWORD
                nVersion := _root:RootVersion
                SELF:Read(SELF:_root)
                RETURN nVersion != _root:RootVersion

            END GET
        END PROPERTY

        INTERNAL METHOD CheckForChangedBag() AS LOGIC
            LOCAL lChanged := FALSE AS LOGIC
            DbReadMetrics.Count(8) // CDX version check
            IF SELF:BagHasChanged
                DbReadMetrics.Count(9) // CDX refresh
                lChanged := TRUE
                SELF:_PageList:Clear()
                // Add new versions of Root and Taglist to the cache
                SELF:Root:Read()
                SELF:_tagList:Read()
                SELF:_PageList:Add(SELF:Root)
                SELF:_PageList:Add(SELF:_tagList)
            ENDIF
            RETURN lChanged

        PROPERTY IsHot AS LOGIC
        GET
            // return true as soon as one tag is hot
            FOREACH oTag AS CdxTag IN SELF:Tags
                IF oTag:IsHot
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN FALSE
        END GET
        END PROPERTY
        #endregion

#region Common Locking code
        PRIVATE _useFoxLock     := FALSE AS LOGIC
        PRIVATE _sharedLocks    := 0 AS LONG
        PRIVATE _exclusiveLocks := 0 AS LONG
        PRIVATE _needsLock := FALSE AS LOGIC
        PRIVATE _lastLockTick   := 0 AS INT
        STATIC PRIVATE rand := Random{100} AS System.Random

        INTERNAL PROPERTY LockNeedsRefresh AS LOGIC
            GET
                IF SELF:GetActiveTxnOverlay(FALSE) != NULL
                    RETURN TRUE
                ENDIF
                VAR refresh := XSharp.RuntimeState.GetValue<REAL8>(Set.Refresh)
                IF refresh <= 0
                    RETURN TRUE
                ENDIF
                VAR tick := System.Environment.TickCount
                IF refresh > 0 .AND. (DWORD)(tick - _lastLockTick) >= 1000*refresh
                    RETURN TRUE
                ENDIF
                RETURN FALSE
            END GET
        END PROPERTY

        PRIVATE METHOD _LockRetry(nOffSet AS INT64, nLen AS INT64,sPrefix AS STRING) AS VOID
            LOCAL result := FALSE AS LOGIC
            // note that there is no wait here. Research showed that the VO/Vulcan drivers
            // also did not wait
            REPEAT
                result := SELF:_stream:SafeLock(nOffSet, nLen)
            UNTIL result
            //DebOut32( "Locked " +nOffSet:ToString()+" "+nLen:ToString())

        PRIVATE METHOD _Unlock(nOffSet AS INT64, nLen AS INT64) AS LOGIC
            VAR res := SELF:_stream:SafeUnlock(nOffSet, nLen)
            //IF res
            //    NOP // DebOut32( "UnLocked " +nOffSet:ToString()+" "+nLen:ToString())
            //ELSE
            //    //DebOut32( "UnLock FAILED " +nOffSet:ToString()+" "+nLen:ToString())
            //ENDIF
            RETURN res

        INTERNAL PROPERTY IsLocked AS LOGIC
            GET
                BEGIN LOCK SELF
                    RETURN SELF:_exclusiveLocks > 0 .OR. SELF:_sharedLocks > 0
                END LOCK
            END GET
        END PROPERTY

        INTERNAL METHOD NeedsLock() AS VOID
            IF SELF:Shared && !IsLocked
                SELF:_needsLock := TRUE
            ENDIF
            RETURN

        INTERNAL METHOD NeedsNoLock() AS VOID
            IF SELF:Shared
                SELF:_needsLock := FALSE
            ENDIF
            RETURN

        INTERNAL METHOD ThrowIfNeedsLock() AS VOID
            IF SELF:_needsLock && SELF:Shared && ! SELF:IsLocked
                THROW CdxLockException{}
            ENDIF
            RETURN

        INTERNAL METHOD SLock() AS LOGIC
            SELF:_needsLock := FALSE
            IF !SELF:Shared
                SELF:RefreshOverlay()
                RETURN TRUE
            ENDIF
            VAR overlay := SELF:GetActiveTxnOverlay(FALSE)
            IF overlay != NULL
                RETURN SELF:LockOverlay(overlay, TRUE)
            ENDIF
            //DebOut32( System.Threading.Thread.CurrentThread:Name+__ENTITY__ )
            BEGIN LOCK SELF
                SELF:_sharedLocks += 1
                IF SELF:_exclusiveLocks == 0  .AND. SELF:_sharedLocks == 1
                    IF SELF:_useFoxLock
                        SELF:_SLockFox()
                    ELSE
                        SELF:_SLockComix()
                    ENDIF
                    SELF:CheckForChangedBag()
                ENDIF
            END LOCK
            RETURN TRUE



        // RI can probe a parent while the child holds its own write lock.
        // Do not wait on a lock that may in turn depend on that child lock.
        INTERNAL METHOD TryReadLock() AS LOGIC
            IF !SELF:Shared
                SELF:_needsLock := FALSE
                SELF:RefreshOverlay()
                RETURN TRUE
            ENDIF
            VAR overlay := SELF:GetActiveTxnOverlay(FALSE)
            IF overlay != NULL
                RETURN SELF:LockOverlay(overlay, FALSE)
            ENDIF
            IF !System.Threading.Monitor.TryEnter(SELF)
                RETURN FALSE
            ENDIF
            TRY
                IF SELF:_sharedLocks != 0 .OR. SELF:_exclusiveLocks != 0
                    SELF:_sharedLocks += 1
                    RETURN TRUE
                ENDIF
                IF SELF:_useFoxLock
                    IF !SELF:_stream:SafeLock(FoxSLockOfs, FoxSLockLen)
                        RETURN FALSE
                    ENDIF
                ELSE
                    SELF:_sLockOffSet := SELF:randNum()
                    IF !SELF:_stream:SafeLock(_OR(ComixSLockOfs, SELF:_sLockOffSet), 1)
                        RETURN FALSE
                    ENDIF
                ENDIF
                SELF:_sharedLocks := 1
                SELF:_needsLock := FALSE
                TRY
                    SELF:CheckForChangedBag()
                CATCH
                    SELF:UnLock()
                    THROW
                END TRY
                RETURN TRUE
            FINALLY
                System.Threading.Monitor.Exit(SELF)
            END TRY

        INTERNAL METHOD XLock() AS LOGIC
            SELF:_needsLock := FALSE
            IF !SELF:Shared
                RETURN TRUE
            ENDIF
            IF SELF:TryLockOverlayForWrite()
                RETURN TRUE
            ENDIF
            //DebOut32( System.Threading.Thread.CurrentThread:Name+__ENTITY__ )
            BEGIN LOCK SELF
                IF SELF:_exclusiveLocks == 0
                    IF _useFoxLock
                        SELF:_xLockFox()
                    ELSE
                        SELF:_xLockComix()
                    ENDIF
                ENDIF
                SELF:_exclusiveLocks += 1
                TRY
                    IF SELF:_exclusiveLocks == 1 .AND. SELF:CheckForChangedBag()
                        FOREACH VAR oTag IN SELF:Tags
                            oTag:Stack:Clear()
                        NEXT
                    ENDIF
                CATCH
                    SELF:UnLock()
                    THROW
                END TRY
            END LOCK
            RETURN TRUE


        INTERNAL METHOD UnLock() AS VOID
            SELF:_needsLock := FALSE
            IF !SELF:Shared
                RETURN
            ENDIF
            VAR overlay := SELF:GetActiveTxnOverlay(FALSE)
            IF overlay != NULL
                SELF:UnlockOverlay(overlay)
                RETURN
            ENDIF
            //DebOut32( System.Threading.Thread.CurrentThread:Name+__ENTITY__ )
            BEGIN LOCK SELF
                IF _useFoxLock
                    SELF:_UnLockFox()
                ELSE
                    SELF:_UnLockComix()
                ENDIF
            END LOCK
            _lastLockTick := System.Environment.TickCount
            RETURN
#endregion
    #region FoxPro compatible locking
        PRIVATE CONST FoxXLockOfs		:= 0x7ffffffe AS INT64
        PRIVATE CONST FoxXLockLen		:= 1          AS INT64
        PRIVATE CONST FoxSLockOfs		:= 0x7ffffffe AS INT64
        PRIVATE CONST FoxSLockLen		:= 1 AS DWORD

        PRIVATE METHOD _SLockFox() AS VOID
            SELF:_LockRetry(FoxSLockOfs, FoxSLockLen,"S")
            RETURN


        PRIVATE METHOD _xLockFox() AS VOID
            SELF:_LockRetry(FoxXLockOfs, FoxXLockLen,"X")
            RETURN


        PRIVATE METHOD _UnLockFox() AS VOID
            IF SELF:_sharedLocks > 0
                SELF:_sharedLocks -= 1
                IF SELF:_sharedLocks == 0
                    SELF:_Unlock(FoxSLockOfs, FoxSLockLen)
                ENDIF
            ELSEIF SELF:_exclusiveLocks > 0
                SELF:_exclusiveLocks -= 1
                IF SELF:_exclusiveLocks == 0
                    SELF:_UpdateRootVersion()
                    SELF:_Unlock(FoxXLockOfs, FoxXLockLen)
                ENDIF
            ENDIF
            RETURN

    #endregion
    #region Comix Compatible locking
        PRIVATE _sLockGate      := 0 AS LONG        // For CmxLock
        PRIVATE _sLockOffSet    := 0 AS DWORD       // For CmxLock
        PRIVATE _xLockedInOne   := FALSE AS LOGIC
        INTERNAL _LockOffSet    := 0 AS LONG
        PRIVATE CONST SLockGateCount    := 10 AS LONG
        PRIVATE CONST ComixXLockOfs		:= 0xfffeffff AS INT64
        PRIVATE CONST ComixSLockOfs		:= 0xffff0000 AS INT64
        PRIVATE CONST ComixXLockLen		:= 0x00010000 AS INT64
        STATIC PRIVATE randVal := 0 AS DWORD
        STATIC PRIVATE randInc, randDec AS LONG

        PRIVATE METHOD randNum () AS DWORD
            randInc -= randDec
            IF randInc <= 0
                randInc := DateTime.Now:Millisecond
                randDec := (randInc >> 8) + (randInc & 0xFF) + 1
            ENDIF
            randVal += (DWORD) randInc
            RETURN randVal


        PRIVATE METHOD _SLockComix() AS VOID
            //Debout32("_SlockComix() ")
            IF ++_sLockGate >= SLockGateCount
                _sLockGate := 0
                SELF:_LockRetry(ComixXLockOfs, 1,"S")
                SELF:_Unlock(ComixXLockOfs, 1)
            ENDIF
            SELF:_sLockOffSet := SELF:randNum()
            SELF:_LockRetry( _OR(ComixSLockOfs, _sLockOffSet),1,"S")

        PRIVATE METHOD _xLockComix() AS VOID
            //Debout32("_xLockComix() ")
            SELF:_sLockGate := 0
            Debug.Assert(_sharedLocks == 0)
            IF ! SELF:_stream:SafeLock(ComixXLockOfs, ComixXLockLen+1)
                SELF:_xLockedInOne := FALSE
                SELF:_LockRetry(ComixXLockOfs, 1,"X")
                TRY
                    SELF:_LockRetry(ComixSLockOfs, ComixXLockLen,"X")
                CATCH
                    SELF:_Unlock(ComixXLockOfs, 1)
                    THROW
                END TRY
            ELSE
                SELF:_xLockedInOne := TRUE
            ENDIF

        PRIVATE METHOD _UnLockComix() AS VOID

            IF SELF:_sharedLocks > 0
                SELF:_sharedLocks -= 1
                IF SELF:_sharedLocks == 0
                    SELF:_Unlock(ComixSLockOfs| SELF:_sLockOffSet, 1)
                ENDIF
            ELSEIF SELF:_exclusiveLocks > 0
                SELF:_exclusiveLocks -= 1
                IF SELF:_exclusiveLocks == 0
                    SELF:_UpdateRootVersion()
                    IF SELF:_xLockedInOne
                        SELF:_Unlock(ComixXLockOfs, ComixXLockLen+1)
                    ELSE
                        SELF:_Unlock(ComixXLockOfs, 1)
                        SELF:_Unlock(ComixSLockOfs, ComixXLockLen)
                    ENDIF
                ENDIF
            ENDIF
            RETURN

        PRIVATE METHOD _UpdateRootVersion() AS VOID
            var version := SELF:_root:RootVersion +1
            SELF:_root:RootVersion := version
            SELF:_tagList:Generation := SELF:_root:RootVersion
            FOREACH VAR tag IN SELF:_tagList:Tags
                tag:Header:Generation := SELF:_root:RootVersion
            NEXT
            // Update the pagelist first. otherwise writing the _root will fail.
#ifdef CHECKVERSIONS
            SELF:_PageList:SetVersion(version)
#endif
            SELF:_root:Write()
            IF _newPageAllocated .AND. SELF:GetActiveTxnOverlay(FALSE) == NULL
                _stream:SafeSetLength(_stream:Length)
                _newPageAllocated := FALSE
            ENDIF

    #endregion







    END CLASS
END NAMESPACE
