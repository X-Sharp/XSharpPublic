//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.RDD.Support
USING XSharp.RDD.CDX
USING XSharp.RDD.Enums
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Diagnostics

DEFINE MISSING_PAGE  := 0xFFFFFFFF AS DWORD
DEFINE MISSING_RECNO := 0xFFFFFFFF AS DWORD


//#define TESTCDX

#ifdef TESTCDX
    GLOBAL LOGGING := TRUE AS LOGIC
    GLOBAL VALIDATETREE := FALSE AS LOGIC

#endif

BEGIN NAMESPACE XSharp.RDD
    // Per-evaluation state, including repeated reads of the same field.
    INTERNAL SEALED CLASS CdxKeyFields INHERIT List<INT>
        INTERNAL MemoSample AS STRING
        INTERNAL HasTextMemo AS LOGIC
    END CLASS

    // Inherits all standard DBF and Memo behavior
    // Only adds Order Handling
    /// <include file="XSharp.RDD.Docs.xml" path="doc/DBFCDX/*" />
    [DebuggerDisplay("DBFCDX ({Alias,nq})")];
    PARTIAL CLASS DBFCDX INHERIT DBFFPT IMPLEMENTS IDbIndexCapabilities
        INTERNAL _indexList  AS CdxOrderBagList
        INTERNAL _failedIndexes AS HashSet<STRING>
        INTERNAL _dirtyRead AS LOGIC
        INTERNAL PROPERTY CurrentOrder AS CdxTag GET _indexList:CurrentOrder
        OVERRIDE PROPERTY Driver  AS STRING GET nameof(DBFCDX)
        INTERNAL PROPERTY MustForceRel AS LOGIC GET _RelInfoPending != NULL
        INTERNAL _fieldList AS CdxKeyFields

        PROTECTED VIRTUAL METHOD IsPrimaryOrderTag(tagName AS STRING) AS LOGIC
            RETURN FALSE

        INTERNAL VIRTUAL METHOD TreatsCustomTagFlagAsCandidate(tagName AS STRING, structural AS LOGIC) AS LOGIC
            RETURN FALSE

        INTERNAL VIRTUAL METHOD SupportsOrderCollation() AS LOGIC
            RETURN FALSE

        INTERNAL VIRTUAL METHOD PadsZeroLengthIndexKeys() AS LOGIC
            RETURN FALSE

        INTERNAL VIRTUAL METHOD IsPublishedOrderRecord(record AS DWORD, parentKey AS LOGIC) AS LOGIC
            RETURN SELF:IsLiveRecord(record)

        PUBLIC VIRTUAL PROPERTY SupportsBinaryKeyOptimization AS LOGIC GET !SELF:IsAttachedReader .OR. ;
            SELF:_storageContext:Writer == NULL .OR. !SELF:_storageContext:Writer:IsHot

        // A callback can edit a later row, commit it and return to the same record.
        INTERNAL OVERRIDE PROPERTY EvalPending AS LOGIC GET SELF:IsHot
        INTERNAL OVERRIDE METHOD DbEvalOrder(following AS System.Func<INT, INT>) AS System.Func<INT, INT>
            RETURN SELF:CurrentOrder:OrderCandidates(following)

        INTERNAL OVERRIDE METHOD DbEvalGuard(plan AS DbEvalPlan) AS System.Func<LOGIC>
            IF SELF:IsAttachedReader .OR. SELF:IsHot .OR. !SELF:IsOpen .OR. !SELF:HoldsFileWriteProtection .OR. ;
                SELF:_Parents != 0 .OR. SELF:MustForceRel
                RETURN NULL
            ENDIF
            VAR stream := SELF:Stream
            VAR lockVersion := SELF:FileLockVersion
            plan:Generation := stream:Generation
            VAR tag := SELF:CurrentOrder
            VAR descending := tag != NULL .AND. tag:Descending
            RETURN { => SELF:IsOpen .AND. !plan:Invalid .AND. Object.ReferenceEquals(stream, SELF:Stream) .AND. ;
                SELF:HoldsFileWriteProtection .AND. SELF:FileLockVersion == lockVersion .AND. SELF:_Parents == 0 .AND. ;
                stream:Generation == plan:Generation .AND. Object.ReferenceEquals(tag, SELF:CurrentOrder) .AND. ;
                (tag == NULL .OR. (tag:IsOpen .AND. !tag:HasScope .AND. tag:Descending == descending)) }

        PRIVATE METHOD CheckIndexState(tag AS CdxTag) AS VOID
            IF SELF:IsAttachedReader
                tag?:OrderBag:CheckIndexGeneration()
            ENDIF
            RETURN

        PUBLIC METHOD HasCompleteOrderCoverage(orderNumber AS INT, allowNotDeletedFilter AS LOGIC, isNotDeletedFiltered OUT LOGIC) AS LOGIC
            isNotDeletedFiltered := FALSE
            IF orderNumber <= 0 .OR. SELF:_indexList == NULL
                RETURN FALSE
            ENDIF
            VAR orderInfo := DbOrderInfo{}
            orderInfo:Order := orderNumber
            IF !SELF:_indexList:FindOrder(orderInfo, OUT VAR tag) .OR. tag == NULL .OR. !tag:IsOpen
                RETURN FALSE
            ENDIF
            IF tag:Unique .OR. tag:Custom .OR. tag:HasScope
                RETURN FALSE
            ENDIF
            IF !tag:Conditional
                RETURN TRUE
            ENDIF
            IF allowNotDeletedFilter .AND. tag:IsCanonicalNotDeletedCondition()
                isNotDeletedFiltered := TRUE
                RETURN TRUE
            ENDIF
            RETURN FALSE

        CONSTRUCTOR()
            SELF(FALSE)

        INTERNAL CONSTRUCTOR(useDbv AS LOGIC)
            SUPER(useDbv)
            _indexList := CdxOrderBagList{SELF}
            _dirtyRead := !RuntimeState.GetValue<LOGIC>(Set.StrictRead)
            RETURN


            #ifdef TESTCDX
            PUBLIC STATIC METHOD StartLogging AS VOID
                LOGGING := TRUE
                RETURN

            PUBLIC STATIC METHOD StopLogging AS VOID
                LOGGING := FALSE
                RETURN

            PUBLIC STATIC METHOD ValidateTree AS VOID
                VALIDATETREE := TRUE
                CoreDb.GoTop()
                VALIDATETREE := FALSE
                RETURN
            #endif


            #region Order Support
            OVERRIDE METHOD GetValue(nFldPos as LONG) AS OBJECT
                IF SELF:_fieldList != NULL
                    SELF:_fieldList:Add(nFldPos)
                    IF SELF IS DBFVFP .AND. !SELF:ReturnRawData .AND. nFldPos > 0 .AND. nFldPos <= SELF:FieldCount
                        VAR field := SELF:_Fields[nFldPos - 1]
                        IF field:FieldType == DbFieldType.Memo .AND. !field:IsBinary
                            SELF:_fieldList:HasTextMemo := TRUE
                            IF SELF:_fieldList:MemoSample != NULL .AND. SELF:EoF
                                RETURN SELF:_fieldList:MemoSample
                            ENDIF
                        ENDIF
                    ENDIF
                ENDIF
                RETURN SUPER:GetValue(nFldPos)
            OVERRIDE METHOD Info(nOrdinal AS INT, oNewValue AS OBJECT) AS OBJECT
	            LOCAL oResult AS OBJECT
                oResult := NULL
                BEGIN SWITCH nOrdinal
                CASE DbInfo.DBI_ROLLBACK WHEN SELF:_storageContext != NULL .AND. SELF:_NewRecord .AND. SELF:_Hot .AND. SELF:_indexList:First != NULL
                    // A cancelled append has no saved key. Remove its provisional row too.
                    SELF:Refresh()
                CASE DbInfo.DBI_DIRTYREAD
                    oResult := SELF:_dirtyRead
                    IF oNewValue IS LOGIC VAR lValue
                        SELF:_dirtyRead := lValue
                    ENDIF
                CASE DbInfo.DBI_STRICTREAD
                    oResult := !SELF:_dirtyRead
                    IF oNewValue IS LOGIC VAR lValue
                        SELF:_dirtyRead := !lValue
                    ENDIF
                OTHERWISE
                    oResult := SUPER:Info(nOrdinal, oNewValue)
                END SWITCH
                RETURN oResult
            OVERRIDE METHOD OrderCreate(orderInfo AS DbOrderCreateInfo ) AS LOGIC
                IF SELF:RejectStorageChange("DBFCDX.OrderCreate")
                    RETURN FALSE
                ENDIF
                VAR result := SELF:_indexList:Create(orderInfo)
                if result
                    SELF:MarkDbfHeader(SELF:_FileName,TRUE)
                endif
                RETURN result

            OVERRIDE METHOD OrderDestroy(orderInfo AS DbOrderInfo ) AS LOGIC
                RETURN !SELF:RejectStorageChange("DBFCDX.OrderDestroy") .AND. SELF:_indexList:Destroy(orderInfo)

            OVERRIDE METHOD OrderCondition(info AS DbOrderCondInfo) AS LOGIC
                RETURN SUPER:OrderCondition(info)

            INTERNAL METHOD ResolveBagPath(fileName AS STRING) AS STRING
                IF File(fileName)
                    RETURN FPathName()
                ENDIF
                IF String.IsNullOrEmpty(Path.GetExtension(fileName))
                    fileName := Path.ChangeExtension(fileName, CdxOrderBag.CDX_EXTENSION)
                    IF File(fileName)
                        RETURN FPathName()
                    ENDIF
                ENDIF
                IF String.IsNullOrEmpty(Path.GetDirectoryName(fileName))
                    RETURN Path.Combine(Path.GetDirectoryName(SELF:_FileName), fileName)
                ENDIF
                RETURN fileName

            OVERRIDE METHOD OrderListAdd( orderInfo AS DbOrderInfo) AS LOGIC
                IF SELF:RejectStorageChange("DBFCDX.OrderListAdd")
                    RETURN FALSE
                ENDIF
                BEGIN LOCK SELF
                    IF !SELF:GoCold()
                        RETURN FALSE
                    ENDIF
                    orderInfo:BagName := SELF:ResolveBagPath(orderInfo:BagName)
                    LOCAL lOk := FALSE AS LOGIC
                    IF SELF:_indexList:FindOrderBag(orderInfo:BagName) == NULL
                        lOk := SELF:_indexList:Add(orderInfo)
                    ELSE
                        // Already open, do nothing
                        lOk := TRUE
                    ENDIF
                    IF RuntimeState.LastRddError != null
                        lOk := FALSE
                    ENDIF
                    IF lOk .and. SELF:CurrentOrder == NULL
                        orderInfo:Order := 1
                        lOk := SELF:OrderListFocus(orderInfo)
                    ENDIF
                    RETURN lOk
                END LOCK


            METHOD _CloseAllIndexes(orderInfo AS DbOrderInfo, lCloseStructural AS LOGIC) AS LOGIC
                IF (lCloseStructural .OR. !orderInfo:AllTags .OR. SELF:_indexList:Bags:Exists({bag => !bag:Structural})) .AND. ;
                    SELF:RejectStorageChange("DBFCDX.OrderListDelete")
                    RETURN FALSE
                ENDIF
                IF !SELF:GoCold()
                    RETURN FALSE
                ENDIF
                RETURN SELF:_indexList:Delete(orderInfo, lCloseStructural) .and. RuntimeState.LastRddError == null

            OVERRIDE METHOD OrderListDelete(orderInfo AS DbOrderInfo) AS LOGIC
                BEGIN LOCK SELF
                    RETURN SELF:_CloseAllIndexes(orderInfo, FALSE)
                END LOCK

            OVERRIDE METHOD OrderListFocus(orderInfo AS DbOrderInfo) AS LOGIC
                BEGIN LOCK SELF
                    IF !SELF:GoCold()
                        RETURN FALSE
                    ENDIF
                    RETURN SELF:_indexList:Focus(orderInfo) .and. RuntimeState.LastRddError == null
                END LOCK

            OVERRIDE METHOD OrderListRebuild() AS LOGIC
                IF SELF:RejectStorageChange("DBFCDX.OrderListRebuild")
                    RETURN FALSE
                ENDIF
                BEGIN LOCK SELF
                    IF SELF:Shared
                        // Error !! Cannot be written !
                        SELF:_dbfError( ERDD.SHARED, XSharp.Gencode.EG_SHARED )
                        RETURN FALSE
                    ENDIF
                    IF SELF:_ReadOnly
                        SELF:_dbfError( ERDD.READONLY, XSharp.Gencode.EG_READONLY)
                        RETURN FALSE
                    ENDIF

                    IF !SELF:GoCold()
                        RETURN FALSE
                    ENDIF
                    VAR previousRecord := SELF:RecNo
                    TRY
                        FOREACH VAR bag IN SELF:_indexList:Bags
                            FOREACH VAR tag IN bag:Tags
                                IF tag:Candidate .OR. (tag:MemoKey .AND. !tag:Custom)
                                    tag:ValidateRebuild()
                                ENDIF
                            NEXT
                        NEXT
                    FINALLY
                        SELF:GoTo(previousRecord)
                    END TRY
                    // Reload tag headers and caches after rebuilding, preserving the original bag order.
                    VAR current := SELF:CurrentOrder
                    IF !SELF:_indexList:Rebuild() .OR. RuntimeState.LastRddError != NULL
                        RETURN FALSE
                    ENDIF
                    VAR bags := SELF:_indexList:Bags:ToArray()
                    FOREACH VAR bag IN bags
                        IF bag:IsPersistent .AND. !bag:Close()
                            RETURN FALSE
                        ENDIF
                    NEXT
                    SELF:_indexList:CurrentOrder := NULL
                    SELF:_indexList:Bags:Clear()
                    LOCAL lOk := TRUE AS LOGIC
                    FOREACH VAR bag IN bags
                        IF bag:ClosedFile
                            VAR structural := String.Equals(Path.ChangeExtension(bag:FullPath, ""), ;
                                Path.ChangeExtension(SELF:FileName, ""), StringComparison.OrdinalIgnoreCase)
                            lOk := SELF:_indexList:Add(DbOrderInfo{}{BagName := bag:FullPath}, structural)
                        ELSE
                            SELF:_indexList:_AddBag(bag)
                            lOk := bag:LoadTags()
                        ENDIF
                        IF !lOk
                            EXIT
                        ENDIF
                    NEXT
                    IF lOk .and. current != null
                        var orderInfo := DbOrderInfo{}
                        orderInfo:BagName := current:OrderBag:FullPath
                        orderInfo:Order   := current:OrderName
                        lOk := SELF:OrderListFocus(orderInfo)
                    ENDIF
                    IF lOk .AND. SELF:_failedIndexes != NULL
                        FOREACH VAR bag IN bags
                            SELF:_failedIndexes:Remove(bag:FullPath)
                        NEXT
                    ENDIF
                    RETURN lOk

                END LOCK

            OVERRIDE METHOD OrderInfo(nOrdinal AS DWORD , info AS DbOrderInfo ) AS OBJECT
                // Numeric DBOI_BAGNAME uses the bag ordinal. Skip tag lookup and refresh.
                IF nOrdinal == DBOI_BAGNAME .AND. info:Order IS LONG VAR nOrder
                    info:Result := SELF:_indexList:BagName(nOrder)
                    RETURN info:Result
                ENDIF
                IF (nOrdinal == DBOI_KEYADD .OR. nOrdinal == DBOI_KEYDELETE .OR. ;
                    (nOrdinal == DBOI_CUSTOM .AND. info:Result IS LOGIC)) .AND. SELF:RejectStorageChange("DBFCDX.OrderInfo")
                    RETURN FALSE
                ENDIF
                LOCAL result AS DWORD
                LOCAL isOk := FALSE AS LOGIC
                LOCAL oBag := NULL AS CdxOrderBag
                LOCAL hasBagName := FALSE AS LOGIC
                result := 0
                SELF:_indexList:FindOrder(info, OUT VAR workOrder)
                IF ! String.IsNullOrEmpty(info:BagName)
                     hasBagName := TRUE
                     oBag := SELF:_indexList:FindOrderBag(info:BagName)
                ENDIF

                IF workOrder == NULL .AND. info:IsEmpty
                    workOrder := SELF:CurrentOrder
                ENDIF

                SELF:CheckIndexState(workOrder)
                BEGIN SWITCH nOrdinal
                CASE DBOI_DEFBAGEXT
                    info:Result := CdxOrderBag.CDX_EXTENSION
                CASE DBOI_CONDITION
                    IF workOrder != NULL
                        info:Result := workOrder:Condition
                    ELSE
                        info:Result := ""
                    ENDIF
                CASE DBOI_EXPRESSION
                    IF workOrder != NULL
                        info:Result := workOrder:Expression
                    ELSE
                        info:Result := ""
                    ENDIF
                CASE DBOI_ORDERCOUNT
                    IF oBag == NULL
                        if hasBagName
                            info:Result := 0
                        else
                            info:Result := SELF:_indexList:Count
                        endif
                    ELSE
                        info:Result := oBag:Tags:Count
                    ENDIF
                CASE DBOI_POSITION
                CASE DBOI_RECNO
                    VAR oState := SELF:_GetState()
                    IF workOrder == NULL
                        info:Result := SELF:RecNo
                    ELSE
                        isOk := workOrder:_getRecPos( REF result)
                        IF isOk
                            info:Result := result
                        ENDIF
                    ENDIF
                    SELF:_SetState(oState)
                CASE DBOI_KEYCOUNT
                    result := 0
                    VAR oState := SELF:_GetState()
                    IF workOrder != NULL
                        info:Result := 0
                        isOk := workOrder:_CountRecords(REF result)
                    ELSE
                        isOk := TRUE
                    ENDIF
                    IF isOk
                        info:Result := result
                    ENDIF
                    SELF:_SetState(oState)
                CASE DBOI_NUMBER
                    info:Result := SELF:_indexList:OrderPos(workOrder)
                CASE DBOI_BAGEXT
                    // according to the docs this should always return the default extension and not the actual extension
                    IF workOrder != NULL
                        info:Result := System.IO.Path.GetExtension(workOrder:OrderBag:FullPath)
                    ELSE
                        info:Result := CdxOrderBag.CDX_EXTENSION
                    ENDIF
                CASE DBOI_FULLPATH
                    IF workOrder != NULL
                        info:Result := workOrder:OrderBag:FullPath
                    ELSE
                        info:Result := String.Empty
                    ENDIF
                CASE DBOI_BAGCOUNT
                    info:Result := SELF:_indexList:BagCount
                CASE DBOI_BAGNAME
                    //CASE DBOI_INDEXNAME // alias
                    IF workOrder != NULL
                        info:Result := workOrder:FileName
                    ELSE
                        info:Result :=String.Empty
                    ENDIF

                CASE DBOI_NAME
                    IF workOrder != NULL
                        info:Result := workOrder:_orderName
                    ELSE
                        info:Result := String.Empty
                    ENDIF
                CASE DBOI_COLLATION
                     info:Result := ""
                     IF workOrder != NULL
                        LOCAL collation as VfpCollation
                        collation := workOrder:Collation
                        if collation  != NULL
                            info:Result := collation:Name
                        ENDIF
                    ENDIF

                CASE DBOI_FILEHANDLE
                    IF workOrder != NULL
                        info:Result := workOrder:OrderBag:Handle
                    ELSE
                        info:Result := IntPtr.Zero
                    ENDIF
                CASE DBOI_FILESTREAM
                    IF workOrder != NULL
                        info:Result := workOrder:OrderBag:RequireFileStream()
                    ELSE
                        info:Result := NULL
                    ENDIF
                CASE DBOI_ISDESC
                    IF workOrder != NULL
                        VAR oldValue  := workOrder:Descending
                        IF info:Result IS LOGIC VAR descend
                            workOrder:Descending := descend
                        ENDIF
                        info:Result := oldValue
                    ELSE
                        info:Result := FALSE
                    ENDIF
                CASE DBOI_ISCOND
                    IF workOrder != NULL
                        info:Result := workOrder:Conditional
                    ELSE
                        info:Result := FALSE
                    ENDIF
                CASE DBOI_KEYTYPE
                    IF workOrder != NULL
                        info:Result := workOrder:KeyType
                    ELSE
                        info:Result := 0
                    ENDIF
                CASE DBOI_KEYSIZE
                    IF workOrder != NULL
                        info:Result := workOrder:KeyLength
                    ELSE
                        info:Result := 0
                    ENDIF
                CASE DBOI_KEYDEC
                    info:Result := 0
                CASE DBOI_HPLOCKING
                    info:Result := FALSE
                CASE DBOI_UNIQUE
                    IF workOrder != NULL
                        info:Result := workOrder:Unique
                    ELSE
                        info:Result := FALSE
                    ENDIF
                CASE DBOI_LOCKOFFSET
                    IF workOrder != NULL
                        info:Result := workOrder:OrderBag:_LockOffSet
                    ELSE
                        info:Result := 0
                    ENDIF
                CASE DBOI_SETCODEBLOCK
                    IF workOrder != NULL
                        info:Result := workOrder:KeyCodeBlock
                    ENDIF
                CASE DBOI_KEYVAL
                    IF workOrder != NULL
                        isOk := TRUE
                        TRY
                            info:Result := SELF:EvalBlock(workOrder:KeyCodeBlock)
                        CATCH ex AS Exception
                            isOk := FALSE
                            SELF:_dbfError(ex, Subcodes.EDB_EXPRESSION, Gencode.EG_SYNTAX, "DBFCDX.OrderInfo")
                        END TRY
                        IF !isOk
                            info:Result := DBNull.Value
                        ENDIF
                    ELSE
                        info:Result := DBNull.Value
                    ENDIF
                CASE DBOI_SCOPETOPCLEAR
                CASE DBOI_SCOPEBOTTOMCLEAR
                    IF workOrder != NULL
                        workOrder:SetOrderScope(info:Result, (DbOrder_Info) nOrdinal)
                    ENDIF
                    info:Result := NULL
                CASE DBOI_SCOPETOP
                CASE DBOI_SCOPEBOTTOM
                    IF workOrder != NULL
                        LOCAL oldValue as OBJECT
                        IF nOrdinal == DBOI_SCOPETOP
                            oldValue := workOrder:TopScope
                        ELSEIF nOrdinal == DBOI_SCOPEBOTTOM
                            oldValue := workOrder:BottomScope
                        ELSE
                            oldValue := DBNull.Value
                        ENDIF
                        IF info:Result != NULL
                            workOrder:SetOrderScope(info:Result, (DbOrder_Info) nOrdinal)
                        ENDIF
                        info:Result := oldValue
                    ELSE
                        info:Result := DBNull.Value
                    ENDIF
                CASE DBOI_KEYADD
                    IF workOrder != NULL
                        info:Result := workOrder:AddKey(SELF:RecNo)
                    ELSE
                        info:Result := FALSE
                    ENDIF
                CASE DBOI_KEYDELETE
                    IF workOrder != NULL
                        info:Result := workOrder:DeleteKey(SELF:RecNo)
                    ELSE
                        info:Result := FALSE
                    ENDIF
                CASE DbOrder_Info.DBOI_CANDIDATE
                    info:Result := workOrder != NULL .AND. workOrder:Candidate
                CASE DbOrder_Info.DBOI_PRIMARY
                    info:Result := workOrder != NULL .AND. workOrder:Candidate .AND. ;
                        SELF:IsPrimaryOrderTag(workOrder:OrderName)
                CASE DBOI_CUSTOM
                    IF workOrder != NULL
                        LOCAL lOld AS LOGIC
                        lOld := workOrder:Custom
                        IF info:Result IS LOGIC VAR custom
                            IF custom
                                workOrder:SetCustom()
                            ENDIF
                        ENDIF
                        info:Result := lOld
                    ELSE
                        info:Result := FALSE
                    ENDIF

                CASE DBOI_USER + 42
                CASE DBOI_DUMP
                    // Dump Cdx to Txt file
                    VAR oState := SELF:_GetState()
                    IF workOrder != NULL
                        workOrder:_dump()
                    ENDIF
                    SELF:_SetState(oState)
                CASE DBOI_VALIDATE
                    // Validate integrity of the current Order
                    VAR oState := SELF:_GetState()
                    IF workOrder != NULL
                        info:Result := workOrder:_validate()
                    ENDIF
                    SELF:_SetState(oState)
                CASE DBOI_SKIPUNIQUE
                    IF workOrder != NULL
                        local nToSkip := 1 as LONG
                        if info:Result IS LONG VAR nNum
                            nToSkip := nNum
                        endif
                        info:Result := workOrder:SkipUnique(nToSkip)
                    ENDIF
                OTHERWISE
                    SUPER:OrderInfo(nOrdinal, info)
                END SWITCH
                RETURN info:Result

            #endregion
        #region relations
        OVERRIDE METHOD ForceRel() AS LOGIC
            LOCAL isOk    := TRUE AS LOGIC
            IF SELF:_RelInfoPending != NULL
                // Save the current context
                LOCAL currentRelation := SELF:_RelInfoPending AS DbRelInfo
                SELF:_RelInfoPending := NULL
                if currentRelation:Parent:EoF
                    //
                    isOk := SELF:GoTo( 0 )
                ELSE
                    isOk := super:_RelSeek(currentRelation )
                ENDIF
            endif

            RETURN isOk
            #endregion
        #region Pack, Zap
        PRIVATE METHOD InvalidateEvaluations() AS VOID
            VAR plan := SELF:ActiveEval
            DO WHILE plan != NULL
                plan:Invalid := TRUE
                plan := plan:Parent
            ENDDO
            RETURN

        OVERRIDE METHOD Pack() AS LOGIC
            SELF:InvalidateEvaluations()
            LOCAL isOk AS LOGIC

            isOk := SUPER:Pack()
            IF isOk
                isOk := SELF:OrderListRebuild()  .and. RuntimeState.LastRddError == null
            ENDIF
            RETURN isOk

        OVERRIDE METHOD Zap() AS LOGIC
            SELF:InvalidateEvaluations()
            LOCAL isOk AS LOGIC

            isOk := SUPER:Zap()
            IF isOk
                isOk := SELF:OrderListRebuild()  .and. RuntimeState.LastRddError == null
            ENDIF
            RETURN isOk

        #endregion

        #region Open, Close, Create

        OVERRIDE METHOD Close() AS LOGIC
            BEGIN LOCK SELF
                TRY
                    VAR saved := SELF:SaveBeforeClose()
                    IF !saved .AND. (SELF:ClosePending .OR. SELF:HasOtherAreas)
                        RETURN FALSE
                    ENDIF
                    VAR closed := SELF:_indexList:Delete(DbOrderInfo{}{AllTags := TRUE}, TRUE)
                    RETURN SELF:CloseTable(saved) .AND. closed
                CATCH ex AS Exception WHEN SELF:HasOtherAreas
                    RuntimeState.LastRddError := ex
                    RETURN FALSE
                FINALLY
                    // A failed writer save must not strand the other areas' streams.
                    IF SELF:HasOtherAreas
                        FOREACH VAR bag IN SELF:_indexList:Bags
                            bag:CloseStream()
                        NEXT
                        SELF:_CloseStorage(TRUE)
                    ENDIF
                END TRY
            END LOCK

        OVERRIDE METHOD Create( openInfo AS DbOpenInfo ) AS LOGIC
            LOCAL isOk AS LOGIC
            LOCAL lMemo := FALSE AS LOGIC
            isOk := SUPER:Create(openInfo)
            IF isOk
                FOREACH VAR fld IN SELF:_Fields
                    IF fld:FieldType:IsMemo()
                        lMemo := TRUE
                        EXIT
                    ENDIF
                NEXT
                /*
                RvdH 2021-08-16 DO not delete the file. VO also does not DO that
                LOCAL cIndex AS STRING
                // Delete index because it may have incorrect index expressions
                cIndex := System.IO.Path.ChangeExtension(SELF:FullPath, ".CDX")
                IF System.IO.File.Exists(cIndex)
                    System.IO.File.Delete(cIndex)
                ENDIF
                */
                IF lMemo
                    SELF:_Header:Version := DBFVersion.FoxPro2WithMemo
                ELSE
                    SELF:_Header:Version := DBFVersion.FoxBaseDBase3NoMemo
                ENDIF
            ENDIF
            RETURN isOk


        INTERNAL METHOD IsStructuralIndex(fileName AS STRING) AS LOGIC
            RETURN String.Equals(Path.ChangeExtension(SELF:FullPath, ".cdx"), Path.GetFullPath(fileName), StringComparison.OrdinalIgnoreCase)

        INTERNAL METHOD CanAttachIndex(indexes AS STRING[]) AS LOGIC
            IF SELF:_indexList:DetachedStructural
                RETURN FALSE
            ENDIF
            LOCAL structural := FALSE AS LOGIC
            LOCAL independent := 0 AS INT
            FOREACH VAR bag IN SELF:_indexList:Bags
                IF bag:Structural != SELF:IsStructuralIndex(bag:FullPath) .OR. ;
                    bag:Tags:Any({tag => !tag:IsOpen .OR. tag:Custom .OR. (tag:Candidate .AND. !tag:OrderBag:Structural)})
                    RETURN FALSE
                ENDIF
                IF bag:Structural
                    structural := TRUE
                ELSEIF indexes != NULL
                    // USE AGAIN INDEX may repeat the existing list, in order.
                    IF independent >= indexes:Length .OR. String.IsNullOrWhiteSpace(indexes[independent]) .OR. ;
                        !String.Equals(bag:FullPath, Path.GetFullPath(SELF:ResolveBagPath(indexes[independent])), StringComparison.OrdinalIgnoreCase)
                        RETURN FALSE
                    ENDIF
                    independent++
                ENDIF
            NEXT
            IF (!structural .AND. SELF:_Header:TableFlags:HasFlag(DBFTableFlags.HasStructuralCDX)) .OR. ;
                (indexes != NULL .AND. independent != indexes:Length)
                RETURN FALSE
            ENDIF
            VAR transaction := SELF:GetActiveTxnTable(FALSE)
            RETURN transaction == NULL .OR. transaction:HasOpenIndexes(SELF:_indexList)

        OVERRIDE METHOD Open(info AS DbOpenInfo) AS LOGIC
            LOCAL lOk AS LOGIC
            lOk := SUPER:Open(info)
            IF lOk
                IF info:CursorSource IS DBFCDX VAR source
                    FOREACH VAR original IN source:_indexList:Bags
                        IF source:_failedIndexes != NULL .AND. source:_failedIndexes:Contains(original:FullPath)
                            SELF:_dbfError(ERDD.READ, Gencode.EG_READ, "DBFCDX.Open", original:FullPath)
                            RETURN FALSE
                        ENDIF
                        VAR bag := CdxOrderBag{SELF}
                        SELF:_indexList:_AddBag(bag)
                        IF !bag:AttachIndexStorage(original)
                            RETURN FALSE
                        ENDIF
                    NEXT
                    RETURN SELF:GoTop()
                ENDIF
                // Open structural index
                IF RuntimeState.AutoOpen
                    SELF:OpenProductionIndex(info)
                    IF RuntimeState.LastRddError != null
                        lOk := FALSE
                    ENDIF
                ENDIF
                SELF:GoTop()
            ENDIF
            RETURN lOk

        PROTECTED METHOD OpenProductionIndex(info AS DbOpenInfo) AS VOID
            VAR cExt  := CdxOrderBag.GetIndexExtFromDbfExt(info:FullName)
            IF ! String.IsNullOrEmpty(cExt)
                VAR cCdxFileName := System.IO.Path.ChangeExtension(info:FullName, cExt)
                IF System.IO.File.Exists(cCdxFileName)
                    LOCAL orderinfo := DbOrderInfo{} AS DbOrderInfo
                    orderinfo:BagName := cCdxFileName
                    SELF:_indexList:Add(orderinfo, TRUE)
                ENDIF
                SELF:MarkDbfHeader(info:FullName,FALSE)
            ENDIF

         PROTECTED METHOD MarkDbfHeader(cFileName as STRING, lForce as LOGIC) AS VOID
            VAR cExt  := CdxOrderBag.GetIndexExtFromDbfExt(cFileName)
            IF ! String.IsNullOrEmpty(cExt)
                VAR cCdxFileName := System.IO.Path.ChangeExtension(cFileName, cExt)
                var wanted := SELF:Header:TableFlags
                LOCAL structural AS LOGIC
                IF SELF IS DBFVFP VAR fox .AND. fox:IsTemporaryIndex(cCdxFileName)
                    structural := SELF:_indexList:DetachedStructural .OR. SELF:_indexList:Bags:Exists({bag => bag:Structural})
                ELSE
                    structural := System.IO.File.Exists(cCdxFileName)
                ENDIF
                IF structural
                    wanted |= DBFTableFlags.HasStructuralCDX
                ELSE
                    wanted &= _NOT(DBFTableFlags.HasStructuralCDX)
                ENDIF
                IF wanted != SELF:Header:TableFlags .or. lForce
                    IF ! SELF:_ReadOnly
                        SELF:Header:TableFlags := wanted
                        SELF:Header:Write()
                    ENDIF
                ENDIF
            ENDIF

        #endregion

        #REGION Move

        INTERNAL METHOD ReadRecord() AS LOGIC
            RETURN SELF:_readRecord()

        OVERRIDE METHOD SetFilter(info AS DbFilterInfo) AS LOGIC
            IF SELF:CurrentOrder != null
                SELF:CurrentOrder:ResetFilter()
            ENDIF
	        SELF:ForceRel()
        RETURN SUPER:SetFilter(info)

        OVERRIDE METHOD ClearFilter() AS LOGIC
            IF SELF:CurrentOrder != null
                SELF:CurrentOrder:ResetFilter()
            ENDIF
	        SELF:ForceRel()
        RETURN SUPER:ClearFilter()


        OVERRIDE METHOD Seek(seekInfo AS DbSeekInfo ) AS LOGIC
            BEGIN LOCK SELF
                VAR index := SELF:CurrentOrder
                IF index == NULL
                    SELF:_dbfError(Subcodes.ERDD_DATATYPE, Gencode.EG_NOORDER)
                    RETURN FALSE
                ENDIF
                SELF:CheckIndexState(index)
                IF !index:Seek(seekInfo)
                    RETURN FALSE
                ENDIF
                SELF:_CheckEofBof()
                RETURN TRUE
            END LOCK

        OVERRIDE METHOD GoBottom() AS LOGIC
            BEGIN LOCK SELF
                IF SELF:IsHot .AND. !SELF:GoCold()
                    RETURN FALSE
                ENDIF
                LOCAL result AS LOGIC
                IF SELF:CurrentOrder != NULL
                    SELF:CheckIndexState(SELF:CurrentOrder)
                    result := SELF:CurrentOrder:GoBottom()
                    if (! result)
                        SELF:_SetEOF(TRUE)
                        SELF:_SetBOF(TRUE)
                    ELSE
                        SELF:_CheckEofBof()
                    ENDIF
                ELSE
                    result := SUPER:GoBottom()
                ENDIF
                RETURN result
            END LOCK

        OVERRIDE METHOD GoTop() AS LOGIC
            BEGIN LOCK SELF
                IF SELF:IsHot .AND. !SELF:GoCold()
                    RETURN FALSE
                ENDIF
                LOCAL result AS LOGIC
                IF SELF:CurrentOrder != NULL
                    SELF:CheckIndexState(SELF:CurrentOrder)
                    result := SELF:CurrentOrder:GoTop()
                    if (! result)
                        SELF:_SetEOF(TRUE)
                        SELF:_SetBOF(TRUE)
                        result := TRUE
                    ELSE
                        SELF:_CheckEofBof()
                    ENDIF
                ELSE
                    result := SUPER:GoTop()
                ENDIF
                RETURN result
            END LOCK

        METHOD __Goto(nRec AS DWORD) AS LOGIC
            // Skip without reset of stack
            RETURN SUPER:GoTo(nRec)

        OVERRIDE METHOD GoTo(nRec AS DWORD) AS LOGIC
            LOCAL result AS LOGIC
            IF !SELF:GoCold()
                RETURN FALSE
            ENDIF
            IF SELF:CurrentOrder != NULL
                SELF:CurrentOrder:ClearStack() // force to reseek later
            ENDIF
            result := SUPER:GoTo(nRec)
            RETURN result

        OVERRIDE METHOD SkipRaw( move AS LONG ) AS LOGIC
            BEGIN LOCK SELF
                IF SELF:IsHot .AND. !SELF:GoCold()
                    RETURN FALSE
                ENDIF
                LOCAL result AS LOGIC
                IF move == 0 .AND. (SUPER:_fLocked .OR. SUPER:_Locks:Contains(SUPER:RecNo)) .AND. SUPER:_BufferValid
                    return self:GoCold()
                ELSEIF SELF:CurrentOrder != NULL
                    SELF:CheckIndexState(SELF:CurrentOrder)
                    result := SELF:CurrentOrder:SkipRaw(move)
                    SELF:_CheckEofBof()
                ELSE
                    result := SUPER:SkipRaw(move)
                ENDIF
                RETURN result
            END LOCK

        #ENDREGION

        #REGION GoCold, GoHot, Flush
        OVERRIDE METHOD GoCold() AS LOGIC
            BEGIN LOCK SELF
                IF !SELF:IsHot
                    RETURN TRUE
                ENDIF
                IF SELF:_storageContext != NULL .AND. !SELF:_CheckReadOnlyWrite()
                    RETURN FALSE
                ENDIF
                VAR publish := SELF:HasOtherAreas
                IF !SELF:Shared
                    FOREACH VAR bag IN SELF:_indexList:Bags
                        bag:GenerationBeforeSave := bag:Generation
                        publish := publish .AND. bag:IsPublished
                    NEXT
                ENDIF
                VAR saved := FALSE
                SELF:_recordWritten := FALSE
                TRY
                    saved := SELF:_indexList:GoCold() .AND. SUPER:GoCold()
                    IF !saved
                        RETURN FALSE
                    ENDIF
                FINALLY
                    SELF:CompleteKeyChanges()
                    // A fresh attachment must not accept pages written before a failed DBF save.
                    IF !saved .AND. !SELF:Shared
                        FOREACH VAR bag IN SELF:_indexList:Bags
                            IF bag:Generation != bag:GenerationBeforeSave
                                SELF:_failedIndexes ??= HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
                                SELF:_failedIndexes:Add(bag:FullPath)
                            ENDIF
                        NEXT
                    ENDIF
                END TRY
                IF publish
                    FOREACH VAR bag IN SELF:_indexList:Bags
                        bag:PublishIndexGeneration()
                    NEXT
                ENDIF
                IF SELF:_pendingMemoChanges != NULL
                    SELF:ReleasePendingMemoBlocks(TRUE)
                ENDIF
                RETURN TRUE
            END LOCK

         OVERRIDE METHOD GoHot() AS LOGIC
            LOCAL isOk AS LOGIC

            isOk := TRUE
            BEGIN LOCK SELF
                isOk := SUPER:GoHot()
                IF !isOk
                    RETURN isOk
                ENDIF
                RETURN SELF:_indexList:GoHot()
            END LOCK

        OVERRIDE METHOD Flush() AS LOGIC
            BEGIN LOCK SELF
                RETURN SUPER:Flush() .AND. SELF:_indexList:Flush()
            END LOCK

        #endregion

        INTERNAL METHOD _GetState() AS CdxState
            RETURN CdxState{} {EoF := SELF:EoF, BoF := SELF:BoF, RecNo := SELF:RecNo}

        INTERNAL METHOD _SetState(oState AS CdxState) AS VOID
            SELF:__Goto(oState:RecNo)
            SELF:_SetEOF(oState:EoF)
            SELF:_SetBOF(oState:BoF)

        INTERNAL CLASS CdxState
            PROPERTY EoF AS LOGIC AUTO
            PROPERTY BoF AS LOGIC AUTO
            PROPERTY RecNo AS DWORD AUTO
        END CLASS
    END CLASS

END NAMESPACE
