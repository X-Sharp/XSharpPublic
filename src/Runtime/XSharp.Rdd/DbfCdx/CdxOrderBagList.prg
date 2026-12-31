//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.Collections.Generic
USING XSharp.RDD.Support
USING System.IO

BEGIN NAMESPACE XSharp.RDD.CDX
    /// <include file="XSharp.RDD.Docs.xml" path="doc/CdxOrderBagList/*" />
    INTERNAL SEALED CLASS CdxOrderBagList
        PRIVATE _oRdd AS DBFCDX
        PRIVATE _bags AS List<CdxOrderBag>

        INTERNAL PROPERTY CurrentOrder AS CdxTag AUTO
        INTERNAL PROPERTY DetachedStructural AS LOGIC AUTO GET PRIVATE SET
        INTERNAL PROPERTY BagCount AS LONG GET _bags:Count
        INTERNAL PROPERTY Bags AS List<CdxOrderBag> GET _bags

        INTERNAL PROPERTY First AS CdxOrderBag GET IIF(_bags:Count > 0, _bags[0], NULL)
        INTERNAL CONSTRUCTOR(oRdd AS DBFCDX)
            _oRdd := oRdd
            _bags := List<CdxOrderBag>{}
            RETURN

        INTERNAL METHOD Add(info AS DbOrderInfo, lStructural := FALSE AS LOGIC) AS LOGIC
            LOCAL oBag := NULL AS CdxOrderBag
            LOCAL isOk := FALSE AS LOGIC
            // add Existing order bag to the list.
            // looks for bags through the normal paths
            IF File(info:BagName)
                info:BagName := FPathName()
            ELSE
                // Suggestion from Leonid to handle short path names
                info:BagName := Path.Combine( Path.GetDirectoryName(info:BagName), Path.GetFileName(info:BagName) ) // Short name (MS-DOS 8.3) -> Long Name (if necessary)
            ENDIF
            IF SELF:FindOrderBag(info:BagName) == NULL_OBJECT
                TRY
                    oBag := CdxOrderBag{_oRdd}
                    oBag:Structural := lStructural .OR. (_oRdd IS DBFVFP VAR fox .AND. ;
                        (SELF:DetachedStructural .OR. (fox:IsDbcTable .AND. RuntimeState.Dialect == XSharpDialect.FoxPro)) .AND. ;
                        fox:IsStructuralIndex(info:BagName))
                    _bags:Add(oBag)
                    isOk := oBag:Open(info)
                    IF isOk
                        if XSharp.RuntimeState.AutoOrder != 0 .and. self:CurrentOrder == null ;
                            .and. oBag:Tags:Count > 0
                            SELF:CurrentOrder := oBag:Tags[0]
                        ENDIF
                    ELSE
                        oBag:CloseStream()
                        _bags:Remove(oBag)
                    ENDIF
                    IF isOk .AND. oBag:Structural
                        SELF:DetachedStructural := FALSE
                        SELF:_oRdd:Header:TableFlags |= DBFTableFlags.HasStructuralCDX
                    ENDIF
                CATCH e AS Exception
                    XSharp.RuntimeState.LastRddError := e
                    IF oBag != NULL
                        oBag:CloseStream()
                        SELF:_bags:Remove(oBag)
                    ENDIF
                    isOk := FALSE
                END TRY
            ENDIF
            RETURN isOk
        INTERNAL METHOD _AddBag(oBag AS CdxOrderBag) AS VOID
            _bags:Add(oBag)
            RETURN
        INTERNAL METHOD Create(info AS DbOrderCreateInfo) AS LOGIC
                LOCAL oBag := NULL AS CdxOrderBag
                LOCAL success := FALSE AS LOGIC
                VAR previous := SELF:CurrentOrder
                TRY
                    IF String.IsNullOrEmpty(info:BagName)
                        info:BagName := Path.ChangeExtension(_oRdd:FullPath, CdxOrderBag.CDX_EXTENSION)
                    ENDIF
                    IF File(info:BagName)
                        info:BagName := FPathName()
                    ENDIF
                    oBag := SELF:FindOrderBag(info:BagName)
                    IF oBag == NULL_OBJECT
                        // bag does not exist
                        IF String.IsNullOrEmpty(Path.GetExtension(info:BagName))
                            info:BagName := Path.ChangeExtension(info:BagName, CdxOrderBag.CDX_EXTENSION)
                        ENDIF
                        VAR temporary := _oRdd IS DBFVFP VAR fox .AND. fox:IsTemporaryIndex(info:BagName)
                        IF File(info:BagName) .AND. (!temporary .OR. SELF:DetachedStructural)
                            IF !SELF:Add(DbOrderInfo{}{BagName := FPathName()})
                                RETURN FALSE
                            ENDIF
                            oBag := SELF:FindOrderBag(info:BagName)
                        ELSE
                            oBag := CdxOrderBag{_oRdd}
                            IF !oBag:CreateBag(info:BagName)
                                SELF:_oRdd:_dbfError(FException(), Subcodes.EDB_CREATEINDEX, Gencode.EG_CREATE, "CdxOrderBagList.Create")
                                RETURN FALSE
                            ENDIF
                            info:BagName := oBag:FullPath
                            IF _oRdd IS DBFVFP VAR area .AND. area:DeleteOnClose
                                oBag:Structural := area:IsStructuralIndex(info:BagName)
                            ELSE
                                oBag:Structural := String.Equals(Path.GetFileNameWithoutExtension(_oRdd:FullPath), ;
                                    Path.GetFileNameWithoutExtension(info:BagName), StringComparison.OrdinalIgnoreCase)
                            ENDIF
                            _bags:Add(oBag)
                        ENDIF
                    ENDIF
                    success := oBag:OrderCreate(info)
                    RETURN success .AND. SELF:Focus(DbOrderInfo{}{BagName := info:BagName, Order := info:Order})
                CATCH AS RddError
                    THROW
                CATCH ex AS Exception
                    SELF:_oRdd:_dbfError(ex, Subcodes.EDB_CREATEINDEX,Gencode.EG_CORRUPTION,  "CdxOrderBagList.Create")
                    RETURN FALSE
                FINALLY
                    IF !success .AND. oBag != NULL
                        IF oBag:Created .AND. (oBag:Tags == NULL .OR. oBag:Tags:Count == 0)
                            _bags:Remove(oBag)
                            IF oBag:CloseStream() .AND. oBag:ClosedFile
                                FErase(oBag:FullPath)
                            ENDIF
                        ENDIF
                        IF previous != NULL .AND. previous:OrderBag:Tags:Contains(previous)
                            SELF:CurrentOrder := previous
                        ENDIF
                    ENDIF
                END TRY

        INTERNAL METHOD Close(orderInfo AS DbOrderInfo) AS LOGIC
            // close the bag that matches the orderinfo. Structural indexes are also closed. Is that correct ?
            IF SELF:FindOrder(orderInfo, OUT VAR oTag)
                IF oTag != NULL
                    VAR bag := oTag:OrderBag
                    RETURN SELF:_CloseBag(bag)
                ENDIF
            ENDIF
            RETURN FALSE

        INTERNAL METHOD _CloseBag(oBag AS CdxOrderBag, dropping := FALSE AS LOGIC) AS LOGIC
            IF !dropping .AND. !oBag:IsPersistent
                oBag:RequireFileStream()
            ENDIF
            VAR lOk := oBag:Close()
            // worker method to close bags and remove them from the list
            IF lOk .AND. _bags:Remove(oBag) .AND. oBag:Structural
                SELF:DetachedStructural := !dropping
            ENDIF
            RETURN lOk

        INTERNAL METHOD Delete(orderInfo AS DbOrderInfo, lCloseStructural AS LOGIC) AS LOGIC
            LOCAL oStruct := NULL AS CdxOrderBag
            LOCAL lOk := TRUE AS LOGIC
            IF orderInfo:AllTags
                SELF:CurrentOrder := NULL
                FOREACH oBag AS CdxOrderBag IN _bags
                    IF lCloseStructural .OR. !oBag:Structural
                        lOk := oBag:Close() .AND. lOk
                    ELSE
                        oStruct := oBag
                    ENDIF
                NEXT
                _bags:Clear()
                IF lCloseStructural
                    SELF:DetachedStructural := FALSE
                ENDIF
                IF oStruct != NULL
                    _bags:Add(oStruct)
                ENDIF
            ELSE
                IF ! String.IsNullOrEmpty(orderInfo:BagName)
                    VAR oBag := SELF:FindOrderBag(orderInfo:BagName)
                    IF oBag != NULL
                        lOk := SELF:_CloseBag(oBag)
                    ENDIF
                ELSE
                    IF SELF:FindOrder(orderInfo, OUT VAR oTag)
                        IF oTag != NULL
                            VAR oBag := oTag:OrderBag
                            lOk :=  SELF:_CloseBag(oBag)
                        ENDIF
                    ENDIF
                ENDIF
                SELF:CurrentOrder := NULL
            ENDIF
            RETURN lOk

        INTERNAL METHOD Destroy(orderInfo AS DbOrderInfo) AS LOGIC
            // destroy the first bag that matches the orderInfo.
            // when 2 bags exist with the same tag name then the first one will be destroyed.
            IF SELF:FindOrder(orderInfo, OUT VAR oTag)
                IF oTag != NULL
                    VAR bag := oTag:OrderBag
                    RETURN bag:Destroy(oTag)
                ELSE
                    SELF:_oRdd:_dbfError( Subcodes.EDB_ORDDESTROY,Gencode.EG_ARG,   "CdxOrderBagList.Destroy", "Order "+orderInfo:Order:ToString()+" does not exist")
                ENDIF
            ENDIF
            RETURN FALSE

        INTERNAL PROPERTY IsHot AS LOGIC
            GET
                // return TRUE as soon as one bag is hot
                FOREACH oBag AS CdxOrderBag IN _bags
                    IF oBag:IsHot
                        RETURN TRUE
                    ENDIF
                NEXT
                RETURN FALSE
            END GET
        END PROPERTY

        INTERNAL METHOD GoCold() AS LOGIC
            LOCAL lOk AS LOGIC
            // Process all even of one fails
            lOk := TRUE
            FOREACH oBag AS CdxOrderBag IN _bags
                IF ! oBag:GoCold()
                    lOk := FALSE
                ENDIF
            NEXT
            RETURN lOk

        INTERNAL METHOD GoHot() AS LOGIC
            LOCAL lOk AS LOGIC
            // Process all even of one fails
            lOk := TRUE
            FOREACH oBag AS CdxOrderBag IN _bags
                IF ! oBag:GoHot()
                    lOk := FALSE
                ENDIF
            NEXT
            RETURN lOk

        INTERNAL METHOD Flush() AS LOGIC
            LOCAL lOk AS LOGIC
            // Process all even of one fails
            lOk := TRUE
            FOREACH oBag AS CdxOrderBag IN _bags
                IF ! oBag:Flush()
                    lOk := FALSE
                ENDIF
            NEXT
            RETURN lOk

        INTERNAL METHOD Rebuild() AS LOGIC
            LOCAL lOk AS LOGIC
            lOk := TRUE
            FOREACH oBag AS CdxOrderBag IN _bags
                IF ! oBag:OrderListRebuild()
                    lOk := FALSE
                ENDIF
            NEXT
            RETURN SELF:GoCold() .AND. lOk

        INTERNAL METHOD Focus(orderinfo AS DbOrderInfo) AS LOGIC
            VAR result := SELF:FindOrder(orderinfo, OUT VAR oOrder)
            SELF:CurrentOrder := oOrder
            RETURN result

        // Transaction overlays use canonical paths and ordinal, case-insensitive keys.
        INTERNAL METHOD FindByPath(fullPath AS STRING) AS CdxOrderBag
            FOREACH VAR bag IN _bags
                IF String.Equals(bag:FullPath, fullPath, StringComparison.OrdinalIgnoreCase)
                    RETURN bag
                ENDIF
            NEXT
            RETURN NULL

        INTERNAL METHOD FindOrderBag(cBagName AS STRING) AS CdxOrderBag
            IF ! String.IsNullOrEmpty(cBagName)
                FOREACH oBag AS CdxOrderBag IN _bags
                    IF oBag:MatchesFileName(cBagName)
                        RETURN oBag
                    ENDIF
                NEXT
            ENDIF
            RETURN NULL

        INTERNAL METHOD FindOrderByName(cBagName AS STRING, cName AS STRING, tag OUT CdxTag) AS LOGIC
            // Return first match even if a tag with the same name exists in other bags
            tag  := NULL_OBJECT
            FOREACH oBag AS CdxOrderBag IN _bags
                IF String.IsNullOrEmpty(cBagName) .OR.  oBag:MatchesFileName(cBagName)
                    VAR oTag := oBag:_FindTagByName(cName)
                    IF oTag != NULL
                        tag := oTag
                        RETURN TRUE
                    ENDIF
                ENDIF
            NEXT
            RETURN FALSE

        INTERNAL METHOD FindOrder(orderinfo AS DbOrderInfo, tag OUT CdxTag) AS LOGIC
            tag := NULL
            IF orderinfo:IsEmpty
                tag := SELF:CurrentOrder
                RETURN TRUE
            ENDIF
            IF orderinfo:Order IS STRING VAR name
                // VO truncates the length, so does Xbase++ and Clipper
                // FoxPro does not and refuses to set the order when the name is too long
                if name:Length > CdxOrderBag.MAX_TAGNAME_LEN .and. XSharp.RuntimeState.Dialect != XSharpDialect.FoxPro
                    name := name:Substring(0,CdxOrderBag.MAX_TAGNAME_LEN)
                endif
                RETURN SELF:FindOrderByName(orderinfo:BagName, name, OUT tag)
            ELSEIF orderinfo:Order IS LONG VAR number
                IF number > 0
                    FOREACH oBag AS CdxOrderBag IN _bags
                        IF number <= oBag:Tags:Count
                            tag := oBag:Tags[number-1]
                            RETURN TRUE
                        ELSE
                            number -= oBag:Tags:Count
                        ENDIF
                    NEXT
                ELSEIF number == 0
                    tag := NULL
                    RETURN TRUE
                ENDIF
            ENDIF
            RETURN FALSE

        INTERNAL PROPERTY Count AS INT
            GET
                LOCAL nResult := 0 AS LONG
                FOREACH oBag AS CdxOrderBag IN _bags
                    nResult += oBag:Count
                NEXT
                RETURN nResult
            END GET
        END PROPERTY

        INTERNAL METHOD OrderPos(oTagToFind AS CdxTag) AS LONG
            LOCAL nPos := 0 AS LONG
            // return relative position over all the orderbags
            IF oTagToFind != NULL
                FOREACH oBag AS CdxOrderBag IN _bags
                    FOREACH oTag AS CdxTag IN oBag:Tags
                        ++nPos
                        IF oTag == oTagToFind
                            RETURN nPos
                        ENDIF
                    NEXT
                NEXT
            ENDIF
            RETURN 0

         INTERNAL METHOD BagName(nBagPos AS LONG) AS STRING
            IF nBagPos > 0 .AND. nBagPos <= _bags:Count
               RETURN _bags[nBagPos-1]:FullPath
            ENDIF
            RETURN ""
    END CLASS
END NAMESPACE
