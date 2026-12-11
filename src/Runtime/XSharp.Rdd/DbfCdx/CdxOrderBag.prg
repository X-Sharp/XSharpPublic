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
    /// <include file="XSharp.RDD.Docs.xml" path="doc/CdxOrderBag/*" />
    [DebuggerDisplay("{FullPath,nq} {Tags.Count} tags")];
    INTERNAL SEALED CLASS CdxOrderBag INHERIT BaseIndex
#region constants
    INTERNAL CONST CDX_EXTENSION := ".CDX" AS STRING
    INTERNAL CONST MAX_TAGNAME_LEN := 10 AS LONG

#endregion
        PRIVATE  _newPageAllocated := FALSE AS LOGIC
        PRIVATE _commitJournal AS VfpCommitJournal
        PRIVATE _replayOverlay AS VfpTransactionCdxOverlay
        PRIVATE _seenOverlay AS VfpTransactionCdxOverlay
        PRIVATE _rebuildScratch AS LOGIC
        PRIVATE _transactionReadHeld AS LOGIC
        PRIVATE  _seenOverlayGen := -1 AS INT
        INTERNAL _hFile     AS IntPtr
        INTERNAL _stream    AS FileStream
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
        INTERNAL PROPERTY Handle AS IntPtr GET _hFile
        INTERNAL PROPERTY Stream AS FileStream GET _stream
        INTERNAL PROPERTY Tags AS IList<CdxTag> GET IIF(_tagList == NULL, NULL, _tagList:Tags)
        INTERNAL PROPERTY TagList AS CdxTagList GET _tagList
        INTERNAL PROPERTY Structural AS LOGIC AUTO
        INTERNAL PROPERTY Root      AS CdxFileHeader GET _root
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
                cTag := Path.GetFileNameWithoutExtension(info:BagName)
                if cTag:Length > MAX_TAGNAME_LEN
                    cTag := cTag:Substring(0, MAX_TAGNAME_LEN)
                endif
                info:Order := cTag
            ENDIF
            IF String.IsNullOrEmpty(cTag)
                // Exception ?
                RETURN FALSE
            ENDIF
            var oOldTag := SELF:_oRdd:CurrentOrder
            VAR oTag := SELF:_FindTagByName(cTag)
            VAR lOk := TRUE
            IF oTag != NULL_OBJECT
                IF oTag:Candidate
                    THROW Error{"Cannot replace key constraint tag " + cTag}
                ENDIF
                VAR last := SELF:_tagList:Tags:Count == 1
                SELF:Destroy(oTag)
                IF last
                    SELF:CreateBag(SELF:FullPath)
                    SELF:_oRdd:_indexList:_AddBag(SELF)
                ENDIF
            ENDIF
            oTag := CdxTag{SELF}
            lOk := oTag:Create(info)
            IF lOk
                // Read the tag from disk to get all the normal stuff
                oTag  := CdxTag{SELF,oTag:Header:PageNo, oTag:OrderName, oTag:Candidate}
                SELF:AddTag(oTag)
            ELSE
                IF SELF:Tags:Count == 0
                    SELF:Close()
                    FErase(SELF:FullPath)
                    SELF:_oRdd:_indexList:CurrentOrder := oOldTag
                    SELF:_oRdd:GoTop()
                endif
            ENDIF
            RETURN lOk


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
                // We do not Delete the pages from the tag. Comix also does not do that
                IF SELF:_tagList:Tags:Count == 0
                    LOCAL cFileName := SELF:FullPath AS STRING
                    SELF:_oRdd:_indexList:_CloseBag(SELF)
                    FErase(cFileName)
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
            lOk := TRUE
            lOk := SELF:Close()
            IF lOk
                FErase(cBagName)
                lOk := SELF:CreateBag(cBagName)
            ENDIF
            IF lOk
                FOREACH oTag AS CdxTag IN aTags
                    lOk := oTag:Rebuild()
                    IF ! lOk
                        EXIT
                    ENDIF
                    SELF:AddTag(oTag)
                NEXT
            ENDIF
            SELF:GoCold()
            RETURN lOk


            /// <inheritdoc />
        OVERRIDE METHOD Seek(info AS DbSeekInfo) AS LOGIC
            RETURN SELF:_oRdd:Seek(info)
            /// <inheritdoc />
        OVERRIDE PROPERTY Found AS LOGIC GET SELF:_oRdd:Found
        #endregion

        #region Open and Close etc
        METHOD CreateBag(cBagName AS STRING) AS LOGIC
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
            IF File(cFullName)
                LOCAL openInfo AS DbOrderInfo
                openInfo := DbOrderInfo{}
                openInfo:BagName := FPathName()
                SELF:Open(openInfo)
                RETURN TRUE
            ENDIF
            SELF:_hFile    := FCreate(cFullName)
            SELF:_stream   := FGetStream(SELF:_hFile)
            // Make sure the full name is returned and not the DOS Short Name
            IF SELF:_stream != NULL_OBJECT
                SELF:FullPath := SELF:_stream:Name
            ENDIF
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

        INTERNAL METHOD BuildTransactionReplacement() AS FileStream
            VAR name := Path.Combine(Path.GetTempPath(), Path.GetRandomFileName())
            VAR stream := FileStream{name, FileMode.CreateNew, FileAccess.ReadWrite, FileShare.None, 4096, FileOptions.DeleteOnClose}
            VAR scratch := CdxOrderBag{SELF:_oRdd}
            scratch:_rebuildScratch := TRUE
            scratch:Structural := SELF:Structural
            scratch:FullPath := SELF:FullPath
            scratch:_stream := stream
            TRY
                IF !scratch:InitializeEmptyBag()
                    THROW IOException{"Could not initialize rebuilt index: " + SELF:FullPath}
                ENDIF
                FOREACH VAR tag IN SELF:Tags
                    IF tag:Candidate
                        tag:ValidateCandidateRecords()
                    ENDIF
                    VAR rebuilt := tag:CopyForTransactionRebuild(scratch)
                    IF !rebuilt:Rebuild() .OR. !scratch:AddTag(rebuilt)
                        THROW IOException{"Could not rebuild index tag: " + tag:OrderName}
                    ENDIF
                NEXT
                IF !scratch:SavePages()
                    THROW IOException{"Could not save rebuilt index: " + SELF:FullPath}
                ENDIF
                stream:Flush()
                RETURN stream
            CATCH
                stream:Dispose()
                THROW
            END TRY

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
            LOCAL lOk AS LOGIC
            // Process all tags even if one fails
            lOk := TRUE
            FOREACH tag AS CdxTag IN Tags
                IF ! tag:Close()
                    lOk := FALSE
                ENDIF
            NEXT
            IF ! SELF:_PageList:Flush(FALSE)
                lOk := FALSE
            ENDIF
            IF ! FClose(SELF:_hFile)
                lOk := FALSE
            ENDIF
            SELF:_stream := NULL
            SELF:_hFile  := F_ERROR
            RETURN lOk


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
            SELF:_hFile    := FOpen(cFullName, _OpenInfo:FileMode)
            IF SELF:_hFile == F_ERROR
                RETURN FALSE
            ENDIF
            SELF:_stream   := FGetStream(SELF:_hFile)
            IF SELF:_stream != NULL_OBJECT
                SELF:FullPath := SELF:_stream:Name
            ENDIF
            _root := CdxFileHeader{SELF}
            _root:Read()
            SELF:SetPage(_root)
            VAR nTagList := SELF:_root:RootPage
            VAR page     := SELF:GetPage(nTagList, _root:KeySize, NULL)
            _tagList := CdxTagList{SELF,  page, _root:KeySize}
            SELF:SetPage(_tagList)
            _tagList:ReadTags()
            // No need to Compile expressions again. Is done in ReadTags already
            // If we do want to do it again, then remember to save the LastRddError !
            // FOREACH VAR tag IN Tags
            //    tag:EvaluateExpressions()
            // NEXT
            RETURN TRUE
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
            LOCAL lOk AS LOGIC
            // Process all tags even if one fails
            lOk := TRUE
            FOREACH tag AS CdxTag IN SELF:Tags
                IF ! tag:Flush()
                    lOk := FALSE
                ENDIF
            NEXT
            lOk := SELF:FlushPages() .and. lOk
            IF SELF:GetActiveTxnOverlay(FALSE) != NULL
                RETURN lOk
            ENDIF
            IF XSharp.RuntimeState.GetValue<LOGIC>(Set.HardCommit)
                _stream:Flush(TRUE)
            ELSE
                _stream:Flush(FALSE)
            ENDIF
            RETURN lOk

         INTERNAL METHOD FlushPages() AS LOGIC
            RETURN SELF:_PageList:Flush(TRUE)

         INTERNAL METHOD SavePages() AS LOGIC
            RETURN SELF:_PageList:Flush(TRUE)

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
                    SELF:TrackTransactionOperation(overlay)
                    nPage := overlay:AllocatePage(VfpTransactionManager.CurrentLevel)
                    SELF:_seenOverlayGen := overlay:Generation
                ELSE
                    IF _stream:Length >= Int32.MaxValue
                        var cMessage := "Maximum file size of 2 Gb for CDX file exceeded"
                        DebOut32(cMessage)
                        throw IOException{cMessage}
                    ENDIF
                    nPage   := (DWORD) _stream:Length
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
            VAR overlay := SELF:GetActiveTxnOverlay(FALSE)
            IF overlay != NULL
                RETURN overlay:TryRead(nPage, buffer, SELF:_stream)
            ENDIF
            RETURN SELF:_stream:SafeReadAt(nPage, buffer, buffer:Length)

        METHOD Read(oPage AS CdxPage) AS LOGIC
            SELF:ThrowIfNeedsLock()
            IF SELF:_root != NULL
                oPage:Generation := SELF:_root:RootVersion
            ENDIF
            VAR overlay := SELF:GetActiveTxnOverlay(FALSE)
            IF overlay != NULL
                RETURN overlay:TryRead(oPage:PageNo, oPage:Buffer, SELF:_stream)
            ENDIF
            RETURN SELF:_stream:SafeReadAt(oPage:PageNo, oPage:Buffer, oPage:Buffer:Length)

        METHOD Write(oPage AS CdxPage) AS LOGIC
            LOCAL isOk AS LOGIC
#ifdef CHECKVERSIONS
            SELF:_PageList:CheckVersion(SELF:Root:RootVersion)
#endif
            IF oPage:PageNo == MISSING_PAGE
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
                VAR overlay := SELF:GetActiveTxnOverlay(TRUE)
                IF overlay != NULL
                    SELF:TrackTransactionOperation(overlay)
                    isOk := overlay:Write(oPage:PageNo, oPage:Buffer, VfpTransactionManager.CurrentLevel)
                    SELF:_seenOverlayGen := overlay:Generation
                ELSE
                    SELF:_commitJournal?:Capture(SELF:_stream, oPage:PageNo, oPage:Buffer:Length)
                    isOk := SELF:_stream:SafeWriteAt(oPage:PageNo, oPage:Buffer, oPage:Buffer:Length)
                    IF !isOk .AND. SELF:_commitJournal != NULL
                        THROW IOException{"Failed to write CDX page: " + SELF:FullPath}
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
            IF SELF:BagHasChanged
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

        INTERNAL METHOD GetActiveTxnOverlay(createIfMissing AS LOGIC) AS VfpTransactionCdxOverlay
            IF SELF:_replayOverlay != NULL
                RETURN SELF:_replayOverlay
            ENDIF
            IF !SELF:_rebuildScratch .AND. SELF:_oRdd IS DBFVFP VAR vfp
                RETURN vfp:GetActiveCdxOverlay(SELF, createIfMissing)
            ENDIF
            RETURN NULL

        INTERNAL METHOD TrackTransactionOperation(overlay AS VfpTransactionCdxOverlay) AS VOID
            IF SELF:_replayOverlay == NULL .AND. SELF:_oRdd IS DBFVFP VAR fox
                fox:GetActiveTxnTable(FALSE)?:TrackIndexOperation(SELF, overlay)
            ENDIF
            RETURN

        INTERNAL METHOD DiscardTransactionPages() AS VOID
            SELF:_seenOverlay := NULL
            SELF:_PageList:Clear()
            RETURN

        INTERNAL METHOD TrackTransactionMutation() AS VOID
            VAR overlay := SELF:GetActiveTxnOverlay(TRUE)
            IF overlay != NULL
                IF !SELF:Shared
                    SELF:SyncOverlayGeneration(overlay)
                ENDIF
                SELF:TrackTransactionOperation(overlay)
            ENDIF
            RETURN

        PRIVATE METHOD SyncOverlayGeneration(overlay AS VfpTransactionCdxOverlay) AS VOID
            IF overlay != NULL .AND. (!Object.ReferenceEquals(SELF:_seenOverlay, overlay) .OR. SELF:_seenOverlayGen != overlay:Generation)
                IF SELF:Shared .AND. SELF:_oRdd IS DBFVFP VAR fox
                    fox:InvalidateInputBuffer()
                ENDIF
                SELF:RefreshFromCurrentStorage()
                SELF:_seenOverlay := overlay
                SELF:_seenOverlayGen := overlay:Generation
            ENDIF
            RETURN

        INTERNAL METHOD RefreshAfterTransactionChange() AS VOID
            SELF:_seenOverlayGen := -1
            IF !SELF:Shared .OR. SELF:GetActiveTxnOverlay(FALSE) == NULL
                SELF:RefreshFromCurrentStorage()
            ENDIF
            RETURN

        INTERNAL METHOD RefreshFromCurrentStorage(requireValid := FALSE AS LOGIC) AS VOID
            IF SELF:_root == NULL .OR. SELF:_tagList == NULL
                RETURN
            ENDIF
            SELF:_PageList:Clear()
            VAR rootRead := SELF:_root:Read()
            VAR tagsRead := SELF:_tagList:Read()
            IF requireValid .AND. (!rootRead .OR. !tagsRead)
                THROW IOException{"Could not read the committed index headers: " + SELF:FullPath}
            ENDIF
            SELF:_PageList:Add(SELF:_root)
            SELF:_PageList:Add(SELF:_tagList)
            IF SELF:Tags != NULL
                FOREACH VAR tag IN SELF:Tags
                    tag:RebindTransactionHeader(SELF:_tagList:FindTagPage(tag:OrderName), requireValid)
                NEXT
            ENDIF
            RETURN

        INTERNAL METHOD ReadDiskRootVersionDirect(requireValid := FALSE AS LOGIC) AS DWORD
            VAR buffer := BYTE[]{CDXPAGE_SIZE}
            IF SELF:_stream != NULL .AND. SELF:_stream:SafeReadAt(0, buffer, buffer:Length)
                RETURN CdxFileHeader.ReadRootVersion(buffer)
            ENDIF
            IF requireValid
                THROW IOException{"Could not read the CDX root version: " + SELF:FullPath}
            ENDIF
            RETURN 0u

        INTERNAL METHOD AcquireCommitXLock() AS VOID
            IF !SELF:Shared
                RETURN
            ENDIF
            BEGIN LOCK SELF
                IF SELF:_exclusiveLocks == 0
                    VAR offset := IIF(SELF:_useFoxLock, FoxXLockOfs, ComixXLockOfs)
                    VAR length := IIF(SELF:_useFoxLock, FoxXLockLen, ComixXLockLen + 1)
                    VAR timer := LockTimer{}
                    timer:Start()
                    DO WHILE !SELF:_stream:SafeLock(offset, length)
                        timer:TimeOut(SELF:FullPath, offset, length)
                        System.Threading.Thread.Sleep(1)
                    ENDDO
                    SELF:_xLockedInOne := !SELF:_useFoxLock
                ENDIF
                SELF:_exclusiveLocks += 1
            END LOCK
            RETURN

        INTERNAL METHOD ReleaseCommitXLock(updateRootVersion AS LOGIC) AS VOID
            IF SELF:Shared
                BEGIN LOCK SELF
                    IF SELF:_exclusiveLocks > 0
                        SELF:_exclusiveLocks -= 1
                        IF SELF:_exclusiveLocks == 0
                            TRY
                                IF updateRootVersion
                                    SELF:_UpdateRootVersion()
                                ENDIF
                            FINALLY
                                IF SELF:_useFoxLock
                                    SELF:_Unlock(FoxXLockOfs, FoxXLockLen)
                                ELSE
                                    IF SELF:_xLockedInOne
                                        SELF:_Unlock(ComixXLockOfs, ComixXLockLen + 1)
                                    ELSE
                                        SELF:_Unlock(ComixXLockOfs, 1)
                                        SELF:_Unlock(ComixSLockOfs, ComixXLockLen)
                                    ENDIF
                                ENDIF
                            END TRY
                        ENDIF
                    ENDIF
                END LOCK
            ELSEIF updateRootVersion
                SELF:_UpdateRootVersion()
            ENDIF
            IF !updateRootVersion
                SELF:_seenOverlayGen := -1
            ENDIF
            IF updateRootVersion .AND. SELF:_stream != NULL
                IF XSharp.RuntimeState.GetValue<LOGIC>(Set.HardCommit)
                    SELF:_stream:Flush(TRUE)
                ELSE
                    SELF:_stream:Flush(FALSE)
                ENDIF
            ENDIF
            RETURN

        INTERNAL METHOD WriteCommitPages(overlay AS VfpTransactionCdxOverlay, journal AS VfpCommitJournal) AS VOID
            VAR version := SELF:ReadDiskRootVersionDirect(TRUE)
            SELF:_commitJournal := journal
            TRY
                IF overlay:Replacement != NULL
                    SELF:PublishReplacement(overlay:Replacement, overlay:VirtualLength)
                    SELF:RefreshFromCurrentStorage()
                ENDIF
                SELF:CommitOverlayPagesDirect(overlay:Pages)
                SELF:_root:RootVersion := version
                SELF:_UpdateRootVersion()
                SELF:_stream:Flush(RuntimeState.GetValue<LOGIC>(Set.HardCommit))
            FINALLY
                SELF:_commitJournal := NULL
            END TRY
            RETURN

        PRIVATE METHOD PublishReplacement(replacement AS FileStream, length AS INT64) AS VOID
            VAR offset := 0L
            VAR buffer := BYTE[]{65536}
            DO WHILE offset < replacement:Length
                VAR count := (INT)Math.Min((INT64)buffer:Length, replacement:Length - offset)
                IF !replacement:SafeReadAt(offset, buffer, count)
                    THROW IOException{"Could not read rebuilt index: " + SELF:FullPath}
                ENDIF
                SELF:_commitJournal:Capture(SELF:_stream, offset, count, TRUE)
                IF !SELF:_stream:SafeWriteAt(offset, buffer, count)
                    THROW IOException{"Could not publish rebuilt index: " + SELF:FullPath}
                ENDIF
                offset += count
            ENDDO
            VAR tail := length
            DO WHILE tail < SELF:_stream:Length
                VAR count := Math.Min((INT64)buffer:Length, SELF:_stream:Length - tail)
                SELF:_commitJournal:Capture(SELF:_stream, tail, count, TRUE)
                tail += count
            ENDDO
            IF SELF:_stream:Length > length
                SELF:_stream:SetLength(length)
            ENDIF
            RETURN

        PRIVATE METHOD CommitOverlayPagesDirect(pages AS Dictionary<DWORD, BYTE[]>) AS VOID
            IF pages == NULL .OR. pages:Count == 0
                RETURN
            ENDIF
            VAR offsets := pages:Keys:ToArray()
            System.Array.Sort(offsets)
            FOREACH VAR offset IN offsets
                VAR slice := pages[offset]
                SELF:_commitJournal:Capture(SELF:_stream, offset, slice:Length)
                IF !SELF:_stream:SafeWriteAt(offset, slice, slice:Length)
                    THROW IOException{"Failed to write CDX page during transaction commit: " + SELF:FullPath}
                ENDIF
            NEXT
            SELF:RefreshFromCurrentStorage()
            SELF:_newPageAllocated := TRUE
            RETURN

        INTERNAL METHOD PrepareTransactionView(overlay AS VfpTransactionCdxOverlay) AS VOID
            VAR version := SELF:ReadDiskRootVersionDirect(TRUE)
            VAR length := SELF:_stream:Length
            IF !overlay:NeedsMaterialization .AND. version == overlay:BaseRootVersion .AND. length == overlay:BaseLength
                RETURN
            ENDIF
            IF overlay:Replacement != NULL
                THROW Error{"The committed index changed while a rebuild was staged: " + SELF:FullPath}
            ENDIF
            VAR view := VfpTransactionCdxOverlay{overlay:CanonicalPath, version, length}
            VAR candidates := Dictionary<CdxTag, Dictionary<DWORD, VfpCdxKeyChange>>{}
            VAR savedKeys := Dictionary<CdxTag, RddKeyData>{}
            SELF:_replayOverlay := view
            TRY
                SELF:RefreshFromCurrentStorage(TRUE)
                FOREACH VAR change IN overlay:Changes
                    VAR tag := SELF:_FindTagByName(change:TagName)
                    IF tag == NULL .OR. !String.Equals(tag:ReplayDefinition, change:Definition, StringComparison.Ordinal)
                        THROW Error{"Index tag definition changed during transaction: " + change:TagName}
                    ENDIF
                    IF !savedKeys:ContainsKey(tag)
                        savedKeys:Add(tag, tag:SaveReplayKey())
                    ENDIF
                    IF tag:Candidate
                        IF !candidates:TryGetValue(tag, OUT VAR records)
                            records := Dictionary<DWORD, VfpCdxKeyChange>{}
                            candidates:Add(tag, records)
                        ENDIF
                        IF records:TryGetValue(change:RecordNumber, OUT VAR netChange)
                            netChange:NewKey := change:NewKey
                            records[change:RecordNumber] := netChange
                        ELSE
                            records:Add(change:RecordNumber, change)
                        ENDIF
                    ELSE
                        tag:ApplyRecordedKeyChange(change, TRUE, TRUE)
                    ENDIF
                NEXT
                FOREACH VAR entry IN candidates
                    FOREACH VAR change IN entry:Value:Values
                        entry:Key:ApplyRecordedKeyChange(change, TRUE, FALSE)
                    NEXT
                    FOREACH VAR change IN entry:Value:Values
                        entry:Key:ApplyRecordedKeyChange(change, FALSE, TRUE)
                    NEXT
                NEXT
                IF !SELF:SavePages()
                    THROW IOException{"Could not materialize index pages: " + SELF:FullPath}
                ENDIF
                overlay:InstallRebasedView(view)
            FINALLY
                FOREACH VAR saved IN savedKeys
                    saved:Key:RestoreReplayKey(saved:Value)
                NEXT
                SELF:_replayOverlay := NULL
                SELF:_seenOverlay := NULL
                SELF:_PageList:Clear()
            END TRY
            RETURN

        PRIVATE METHOD EnsureTransactionReadLock(waitForLock AS LOGIC) AS LOGIC
            IF SELF:_transactionReadHeld
                RETURN TRUE
            ENDIF
            SELF:_sLockOffSet := SELF:randNum()
            VAR offset := IIF(SELF:_useFoxLock, FoxSLockOfs, _OR(ComixSLockOfs, SELF:_sLockOffSet))
            VAR timer := LockTimer{}
            timer:Start()
            DO WHILE !SELF:_stream:SafeLock(offset, 1)
                IF !waitForLock
                    RETURN FALSE
                ENDIF
                timer:TimeOut(SELF:FullPath, offset, 1)
                System.Threading.Thread.Sleep(1)
            ENDDO
            SELF:_transactionReadHeld := TRUE
            RETURN TRUE

        PRIVATE METHOD ReleaseTransactionReadLock() AS VOID
            IF SELF:_transactionReadHeld .AND. SELF:_sharedLocks == 0 .AND. SELF:_exclusiveLocks == 0
                VAR offset := IIF(SELF:_useFoxLock, FoxSLockOfs, _OR(ComixSLockOfs, SELF:_sLockOffSet))
                SELF:_Unlock(offset, 1)
                SELF:_transactionReadHeld := FALSE
            ENDIF
            RETURN

        PRIVATE METHOD SyncLockedTransactionOverlay(overlay AS VfpTransactionCdxOverlay) AS VOID
            IF SELF:_sharedLocks == 0 .AND. SELF:_exclusiveLocks == 0
                SELF:PrepareTransactionView(overlay)
            ENDIF
            SELF:SyncOverlayGeneration(overlay)
            RETURN

        INTERNAL METHOD SLock() AS LOGIC
            SELF:_needsLock := FALSE
            IF !SELF:Shared
                VAR nonSharedOverlay := SELF:GetActiveTxnOverlay(FALSE)
                IF nonSharedOverlay != NULL
                    SELF:SyncOverlayGeneration(nonSharedOverlay)
                ENDIF
                RETURN TRUE
            ENDIF
            VAR overlay := SELF:GetActiveTxnOverlay(FALSE)
            IF overlay != NULL
                BEGIN LOCK SELF
                    SELF:EnsureTransactionReadLock(TRUE)
                    TRY
                        SELF:SyncLockedTransactionOverlay(overlay)
                        SELF:_sharedLocks += 1
                    FINALLY
                        SELF:ReleaseTransactionReadLock()
                    END TRY
                END LOCK
                RETURN TRUE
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


        INTERNAL METHOD RefreshRiView() AS VOID
            VAR overlay := SELF:GetActiveTxnOverlay(FALSE)
            IF overlay != NULL
                SELF:SyncOverlayGeneration(overlay)
            ENDIF
            RETURN

        // RI can probe a parent while the child holds its own write lock.
        // Do not wait on a lock that may in turn depend on that child lock.
        INTERNAL METHOD TryReadLock() AS LOGIC
            IF !SELF:Shared
                SELF:_needsLock := FALSE
                VAR nonSharedOverlay := SELF:GetActiveTxnOverlay(FALSE)
                IF nonSharedOverlay != NULL
                    SELF:SyncOverlayGeneration(nonSharedOverlay)
                ENDIF
                RETURN TRUE
            ENDIF
            VAR overlay := SELF:GetActiveTxnOverlay(FALSE)
            IF overlay != NULL
                IF !System.Threading.Monitor.TryEnter(SELF)
                    RETURN FALSE
                ENDIF
                TRY
                    IF !SELF:EnsureTransactionReadLock(FALSE)
                        RETURN FALSE
                    ENDIF
                    SELF:SyncLockedTransactionOverlay(overlay)
                    SELF:_sharedLocks += 1
                    SELF:_needsLock := FALSE
                    RETURN TRUE
                FINALLY
                    SELF:ReleaseTransactionReadLock()
                    System.Threading.Monitor.Exit(SELF)
                END TRY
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
            IF SELF:_oRdd IS DBFVFP VAR vfp .AND. vfp:IsParticipatingInTransaction
                VAR txn := vfp:GetActiveTxnTable(TRUE)
                IF txn != NULL .AND. !txn:IsCommitting
                    BEGIN LOCK SELF
                        SELF:EnsureTransactionReadLock(TRUE)
                        TRY
                            IF vfp:GetActiveCdxOverlay(SELF, FALSE) == NULL
                                SELF:CheckForChangedBag()
                            ENDIF
                            VAR overlay := vfp:GetActiveCdxOverlay(SELF, TRUE)
                            SELF:SyncLockedTransactionOverlay(overlay)
                            SELF:_exclusiveLocks += 1
                        FINALLY
                            SELF:ReleaseTransactionReadLock()
                        END TRY
                    END LOCK
                    RETURN TRUE
                ENDIF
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
                BEGIN LOCK SELF
                    TRY
                        IF SELF:_sharedLocks > 0
                            SELF:_sharedLocks -= 1
                        ELSEIF SELF:_exclusiveLocks > 0
                            SELF:_exclusiveLocks -= 1
                            IF SELF:_exclusiveLocks == 0
                                SELF:_seenOverlayGen := overlay:Generation
                            ENDIF
                        ENDIF
                    FINALLY
                        SELF:ReleaseTransactionReadLock()
                    END TRY
                END LOCK
                _lastLockTick := System.Environment.TickCount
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








