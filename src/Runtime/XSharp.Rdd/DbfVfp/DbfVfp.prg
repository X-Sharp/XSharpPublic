//
// Copyright (c) B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.RDD.Enums
USING XSharp.RDD.CDX
USING XSharp.RDD.Support
USING System.IO
USING System.Collections.Generic
USING System.Diagnostics
USING System.Linq
USING STATIC XSharp.Conversions

BEGIN NAMESPACE XSharp.RDD
/// <include file="XSharp.RDD.Docs.xml" path="doc/DBFVFP/*" />
[DebuggerDisplay("DBFVFP ({Alias,nq})")];
CLASS DBFVFP INHERIT DBFCDX IMPLEMENTS IVfpLinked, IVfpWriteRules, IVfpTransactableRdd
    PRIVATE CONST VFP_BACKLINKSIZE := 262 AS LONG
    PRIVATE oDbcTable       as DbcTable
    PRIVATE _hasWriteRules AS Nullable<LOGIC>
    PRIVATE _restrictInsert AS DbcRelation[]
    PRIVATE _riWriteScope AS VfpRiScope
    INTERNAL PROPERTY IsRiLookup AS LOGIC AUTO
    PRIVATE _restrictUpdate AS KeyValuePair<DbcRelation,DbcTable>[]
    PRIVATE _restrictDelete AS KeyValuePair<DbcRelation,DbcTable>[]
    PRIVATE CONST RiUpdate := 0 AS INT
    PRIVATE CONST RiDelete := 1 AS INT
    PRIVATE CONST RiInsert := 2 AS INT
    PRIVATE _riInsertTrigger AS LOGIC
    PRIVATE _riUpdateTrigger AS LOGIC
    PRIVATE _recordRuleProperties AS DatabasePropertyCollection
    PRIVATE _ruleBuffer AS BYTE[]
    PRIVATE _appendValues AS Dictionary<INT,OBJECT>
    PRIVATE _newMemoBlocks AS List<INT>
    PRIVATE _oldMemoBlocks AS HashSet<INT>
    PRIVATE _validatingRule AS LOGIC
    PRIVATE _ruleBlocks AS Dictionary<STRING,ICodeblock>
    PRIVATE _predicates AS Dictionary<STRING,Func<OBJECT>>
    PUBLIC PROPERTY RecordRuleProperties AS DatabasePropertyCollection
        GET
            RETURN SELF:_recordRuleProperties
        END GET
        SET
            SELF:_recordRuleProperties := value
            SELF:_hasWriteRules := NULL
        END SET
    END PROPERTY

    PRIVATE _defaultColumns AS DbfColumn[]
    PRIVATE _defaultBlocks AS ICodeblock[]

    PROTECT _NullColumn     AS DbfNullColumn            // Column definition for _NullFlags, used in DBFVFP driver
    PROTECT _NullCount      AS LONG   // to count the NULL and Length bits for DBFVFP
    CONSTRUCTOR()
        SUPER()
        SELF:_AllowedFieldTypes := "BCDFGILMNPQTVWY0"
        RETURN
    OVERRIDE PROPERTY NullColumn as DbfNullColumn => SELF:_NullColumn
    OVERRIDE PROPERTY Driver         AS STRING GET nameof(DBFVFP)
    PUBLIC PROPERTY DbcName          AS STRING AUTO
    PUBLIC PROPERTY DbcPosition      AS INT GET DbfHeader.SIZE + SELF:_Fields:Length  * DbfField.SIZE +1
    INTERNAL PROPERTY DeleteOnClose  AS LOGIC AUTO
    PUBLIC NEW PROPERTY FullPath     AS STRING GET SUPER:FullPath
    PUBLIC PROPERTY IsDbcTable       AS LOGIC GET !String.IsNullOrEmpty(SELF:DbcName) .AND. !SELF:_Header:TableFlags:HasFlag(DBFTableFlags.IsDBC)
    PUBLIC PROPERTY IsTemporaryCursor AS LOGIC GET SELF:DeleteOnClose
    PUBLIC PROPERTY IsTransactable   AS LOGIC GET SELF:IsDbcTable .OR. VfpTransactionManager.IsPathTransactable(SELF:FullPath)
    INTERNAL PROPERTY IsParticipatingInTransaction AS LOGIC GET VfpTransactionManager.CurrentLevel > 0 .AND. SELF:IsTransactable

    PRIVATE _publicationGate AS VfpPublicationGate
    PRIVATE _publicationGeneration AS INT

    INTERNAL PROPERTY PublicationGate AS VfpPublicationGate
        GET
            IF SELF:_publicationGate == NULL
                SELF:_publicationGate := VfpPublicationGate.ForPath(VfpTransactionSession.NormalizePath(SELF:FullPath))
            ENDIF
            RETURN SELF:_publicationGate
        END GET
    END PROPERTY

    PRIVATE METHOD TryOpenPublicationAccess(lease OUT VfpPublicationAccess) AS LOGIC
        lease := VfpPublicationAccess{}
        IF SELF:CheckRecoveryPending()
            RETURN FALSE
        ENDIF
        IF !SELF:IsOpen .OR. String.IsNullOrEmpty(SELF:FullPath)
            RETURN TRUE
        ENDIF
        VAR gate := SELF:PublicationGate
        IF !gate:Enter(RuntimeState.DataSession, OUT lease)
            SELF:_dbfError(NULL, Subcodes.ERDD_WRITE_LOCK, Gencode.EG_LOCK_ERROR, "Transaction publication in progress", FALSE)
            RETURN FALSE
        ENDIF
        IF SELF:_publicationGeneration != gate:Generation
            SELF:_publicationGeneration := gate:Generation
            IF !SELF:_Hot
                SELF:_BufferValid := FALSE
                SELF:_InvalidateInputBuffer()
            ENDIF
        ENDIF
        RETURN TRUE

    INTERNAL METHOD GetActiveTxnTable(createIfMissing AS LOGIC) AS VfpTransactionTable
        IF VfpTransactionManager.CurrentLevel == 0 .OR. !SELF:IsTransactable
            RETURN NULL
        ENDIF
        VAR session := VfpTransactionManager.CurrentSession
        IF session == NULL
            RETURN NULL
        ENDIF
        IF session:TryGetParticipant(SELF:FullPath, OUT VAR existing) .AND. existing IS VfpTransactionTable VAR table
            IF table:IsCommitting
                RETURN NULL
            ENDIF
            RETURN table
        ENDIF
        IF !createIfMissing
            RETURN NULL
        ENDIF
        VAR created := VfpTransactionTable{RuntimeState.DataSession, SELF:FullPath, SELF:DeleteOnClose}
        session:RegisterParticipant(created)
        RETURN created

    INTERNAL METHOD GetActiveCdxOverlay(bag AS CdxOrderBag, createIfMissing AS LOGIC) AS VfpTransactionCdxOverlay
        VAR table := SELF:GetActiveTxnTable(createIfMissing)
        IF table == NULL .OR. bag == NULL .OR. String.IsNullOrEmpty(bag:FullPath)
            RETURN NULL
        ENDIF
        IF createIfMissing
            RETURN table:GetOrCreateCdxOverlay(bag)
        ENDIF
        IF table:TryGetCdxOverlay(bag:FullPath, OUT VAR overlay)
            RETURN overlay
        ENDIF
        RETURN NULL

    PUBLIC METHOD FlushPendingTransactionRecord() AS LOGIC
        RETURN SELF:GoCold()

    PUBLIC METHOD DiscardPendingTransactionRecord() AS VOID
        SELF:_Hot := FALSE
        SELF:_NewRecord := FALSE
        SELF:_BufferValid := FALSE
        RETURN

    PUBLIC METHOD RefreshAfterTransactionChange() AS VOID
        SELF:_InvalidateInputBuffer()
        SELF:_BufferValid := FALSE
        SELF:_RecCount := SELF:_calculateRecCount()
        IF SELF:_RecNo > SELF:_RecCount
            SELF:_RecNo := SELF:_RecCount + 1
            SELF:_SetEOF(TRUE)
            SELF:_SetBOF(SELF:_RecCount == 0)
            SELF:_isValid := FALSE
        ENDIF
        FOREACH VAR bag IN SELF:_indexList:Bags
            bag:RefreshAfterTransactionChange()
        NEXT
        RETURN

    PRIVATE METHOD HasOtherOpenAreaForSamePath() AS LOGIC
        VAR session := RuntimeState.DataSession
        IF session == NULL
            RETURN FALSE
        ENDIF
        VAR targetPath := VfpTransactionSession.NormalizePath(SELF:FullPath)
        FOREACH VAR areaNo IN session:OpenAliases:Values
            VAR item := session:GetRDD(areaNo)
            IF !Object.ReferenceEquals(item, SELF) .AND. item IS DBFVFP VAR other .AND. ;
               String.Equals(VfpTransactionSession.NormalizePath(other:FullPath), targetPath, StringComparison.OrdinalIgnoreCase)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    INTERNAL PROPERTY HoldsFileWriteProtection AS LOGIC GET !SELF:Shared .OR. SELF:_fLocked

    INTERNAL METHOD GetCommittedRecordCount() AS DWORD
        RETURN SUPER:_calculateRecCount()

    INTERNAL METHOD _WriteCommittedRecordDirect(recNo AS DWORD, bytes AS BYTE[]) AS LOGIC
        IF !SELF:IsOpen .OR. bytes == NULL
            RETURN FALSE
        ENDIF
        VAR offset := SELF:_getRecordPos(recNo)
        SELF:_wasChanged := TRUE
        RETURN SELF:_oStream:SafeWriteAt(offset, bytes, bytes:Length)

    INTERNAL METHOD _CommitRecCountAndEofDirect(recCount AS DWORD) AS LOGIC
        IF !SELF:_UpdateRecCount(recCount)
            RETURN FALSE
        ENDIF
        RETURN SELF:_putEndOfFileMarker()

    INTERNAL METHOD _FlushDbfStreamDirect() AS VOID
        IF SELF:_oStream != NULL
            IF XSharp.RuntimeState.GetValue<LOGIC>(Set.HardCommit)
                SELF:_oStream:Flush(TRUE)
            ELSE
                SELF:_oStream:Flush(FALSE)
            ENDIF
        ENDIF
        RETURN

    INTERNAL METHOD ReloadAfterFailedPublication() AS VOID
        IF !SELF:_Header:Read()
            THROW IOException{"Could not reload restored DBF header: " + SELF:FullPath}
        ENDIF
        SELF:_InvalidateInputBuffer()
        SELF:_BufferValid := FALSE
        RETURN

    INTERNAL METHOD InvalidateInputBuffer() AS VOID
        SELF:_InvalidateInputBuffer()
        RETURN

    INTERNAL METHOD _UnlockRecordDirect(recordNbr AS DWORD) AS LOGIC
        IF !SELF:IsOpen
            SELF:_Locks:Remove(recordNbr)
            RETURN TRUE
        ENDIF
        VAR iOffset := SELF:_lockScheme:RecnoOffSet(recordNbr, SELF:_RecordLength, SELF:_HeaderLength)
        VAR unlocked := SELF:_oStream:SafeUnlock(iOffset, SELF:_lockScheme:RecordSize)
        SELF:_Locks:Remove(recordNbr)
        RETURN unlocked

    INTERNAL METHOD _UnlockHeaderDirect() AS LOGIC
        SELF:_HeaderLocked := FALSE
        IF !SELF:IsOpen
            RETURN TRUE
        ENDIF
        RETURN SELF:_oStream:SafeUnlock(SELF:_lockScheme:Offset, 1)

    INTERNAL METHOD _CloseDirect() AS LOGIC
        RETURN SUPER:Close()

    INTERNAL METHOD _FindOrOpenBagForCommit(cdxPath AS STRING) AS CdxOrderBag
        VAR normalized := VfpTransactionSession.NormalizePath(cdxPath)
        FOREACH VAR bag IN SELF:_indexList:Bags
            IF String.Equals(VfpTransactionSession.NormalizePath(bag:FullPath), normalized, StringComparison.OrdinalIgnoreCase)
                RETURN bag
            ENDIF
        NEXT
        VAR structuralPath := Path.ChangeExtension(SELF:FileName, CdxOrderBag.GetIndexExtFromDbfExt(SELF:FileName))
        VAR isStructural := String.Equals(VfpTransactionSession.NormalizePath(structuralPath), normalized, StringComparison.OrdinalIgnoreCase)
        VAR orderInfo := DbOrderInfo{}
        orderInfo:BagName := cdxPath
        IF SELF:_indexList:Add(orderInfo, isStructural)
            FOREACH VAR bag IN SELF:_indexList:Bags
                IF String.Equals(VfpTransactionSession.NormalizePath(bag:FullPath), normalized, StringComparison.OrdinalIgnoreCase)
                    RETURN bag
                ENDIF
            NEXT
        ENDIF
        RETURN NULL

    INTERNAL METHOD _CaptureReplaySnapshot() AS VfpReplayRecordSnapshot
        VAR snap := VfpReplayRecordSnapshot{}
        snap:RecNo := SELF:_RecNo
        snap:BufferValid := SELF:_BufferValid
        snap:EoF := SELF:EoF
        snap:BoF := SELF:BoF
        snap:Deleted := SELF:_Deleted
        snap:RecordBuffer := (BYTE[])SELF:_RecordBuffer:Clone()
        RETURN snap

    INTERNAL METHOD _RestoreRecordBufferAfterReplay(snap AS VfpReplayRecordSnapshot) AS VOID
        IF snap == NULL
            RETURN
        ENDIF
        SELF:_RecNo := snap:RecNo
        Array.Copy(snap:RecordBuffer, SELF:_RecordBuffer, SELF:_RecordLength)
        SELF:_BufferValid := snap:BufferValid
        SELF:_SetEOF(snap:EoF)
        SELF:_SetBOF(snap:BoF)
        SELF:_Deleted := snap:Deleted
        IF SELF:_NullColumn != NULL
            SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
        ENDIF
        RETURN

    OVERRIDE METHOD Close() AS LOGIC
        IF SELF:IsRiLookup
            RETURN SUPER:Close()
        ENDIF
        LOCAL lOk AS LOGIC
        // This method deletes the temporary file after the file is closed
        LOCAL cFileName := SELF:_FileName AS STRING
        LOCAL cMemoName := "" AS STRING

        IF SELF:DeleteOnClose
            VAR session := VfpTransactionManager.CurrentSession
            IF session != NULL
                IF session:TryGetParticipant(cFileName, OUT VAR part)
                    part:DiscardOnClose()
                    session:RemoveParticipant(cFileName)
                ENDIF
                session:UnmarkPathTransactable(cFileName)
            ENDIF
        ELSE
            IF SELF:IsParticipatingInTransaction .AND. !SELF:GoCold()
                RETURN FALSE
            ENDIF
            VAR txn := SELF:GetActiveTxnTable(FALSE)
            IF txn != NULL
                IF txn:OwnsAnyLock(SELF) .OR. !SELF:HasOtherOpenAreaForSamePath()
                    txn:ParkDetachedOwner(SELF)
                    RETURN TRUE
                ENDIF
                RETURN SUPER:Close()
            ENDIF
        ENDIF

        IF SELF:_Memo IS AbstractMemo VAR memo
            cMemoName := memo:FileName
        ENDIF
        lOk := SUPER:Close()
        IF lOk .and. SELF:DeleteOnClose
            IF File(cFileName)
                FErase(FPathName())
            ENDIF
            IF ! String.IsNullOrEmpty(cMemoName) .AND. File(cMemoName)
                FErase(FPathName())
            ENDIF
            // delete production index
            cFileName := System.IO.Path.ChangeExtension(cFileName, "cdx")
            IF File(cFileName)
                FErase(FPathName())
            ENDIF
        ELSEIF lOk
            VfpTransactionManager.CurrentSession?:OnWorkareaClosed(RuntimeState.DataSession, cFileName, SELF)
        ENDIF
        RETURN lOk

    OVERRIDE METHOD Create( openInfo AS DbOpenInfo ) AS LOGIC
        LOCAL isOk AS LOGIC
        var aFieldCopy := SELF:_Fields // Save the fields, because the parent Create() will remove the flags
        isOk := SUPER:Create(openInfo)
        SELF:_OemConvert := FALSE
        IF isOk
            SELF:_Fields := aFieldCopy
            SELF:_SetFoxHeader()
        ENDIF
        // read fields again so the field flags are correct, since these depend on the FoxPro version in the header
        // that was just written
        SELF:_readFieldsHeader()

        SELF:_ReadDbcInfo()
        RETURN isOk

    PROTECTED OVERRIDE METHOD _checkField( dbffld REF DbfField) AS LOGIC
        IF dbffld:Type:IsVfp()
            IF dbffld:Flags:HasFlag(DBFFieldFlags.AutoIncrement)
                IF dbffld:Counter == 0
                    dbffld:Counter := 1
                ENDIF
                IF dbffld:IncStep == 0
                    dbffld:IncStep := 1
                ENDIF
            ENDIF
            RETURN TRUE
        ENDIF
        RETURN FALSE

    PROTECTED METHOD _SetFoxHeader() AS VOID
        LOCAL lVar AS LOGIC
        LOCAL lAutoIncr AS LOGIC
        // check for foxpro field types and adjust the header
        lVar        := FALSE
        lAutoIncr   := FALSE
        FOREACH VAR fld IN _Fields
            SWITCH fld:FieldType
            CASE DbFieldType.VarChar
            CASE DbFieldType.VarBinary
            CASE DbFieldType.Blob
                lVar := TRUE
            END SWITCH
            IF fld:Flags:HasFlag(DBFFieldFlags.AutoIncrement)
                lAutoIncr := TRUE
            ENDIF
        NEXT
        IF lAutoIncr
            IF lVar
                SELF:_Header:Version := DBFVersion.VisualFoxProVarChar
            ELSE
                SELF:_Header:Version := DBFVersion.VisualFoxProAutoIncrement
            ENDIF
        ELSEIF lVar
            SELF:_Header:Version := DBFVersion.VisualFoxProVarChar
        ELSE
            SELF:_Header:Version := DBFVersion.VisualFoxPro
        ENDIF
        // Set Flags
        SELF:_Header:TableFlags := DBFTableFlags.None
        IF SELF:_HasMemo
            SELF:_Header:TableFlags |= DBFTableFlags.HasMemoField
        ENDIF
        IF SELF:_indexList != NULL .AND. SELF:_indexList:Count > 0
            VAR orderBag := SELF:_indexList:First
            IF orderBag != NULL .AND. orderBag:Structural
                SELF:_Header:TableFlags |= DBFTableFlags.HasStructuralCDX
            ENDIF
        ENDIF
        LOCAL cExt := System.IO.Path.GetExtension(SELF:_FileName) AS STRING
        IF cExt:ToLower() == ".dbc"
            SELF:_Header:TableFlags  |= DBFTableFlags.IsDBC
        ENDIF
        SELF:_Header:HeaderLen += VFP_BACKLINKSIZE
        SELF:_HeaderLength   += VFP_BACKLINKSIZE
        SELF:_writeHeader()
        // Adjust the file size to accomodate the backlink data
        SELF:_putEndOfFileMarker()
        _oStream:SafeSetLength(SELF:_HeaderLength)
        RETURN

    /// <inheritdoc />
    OVERRIDE METHOD CreateFields(aFields AS RddFieldInfo[]) AS LOGIC
        LOCAL NullCount := 0 AS LONG
        LOCAL nullFld  := NULL AS RddFieldInfo
        LOCAL lOk := FALSE as LOGIC
        // Keep supplied memo widths intact. New VFP SQL declarations default
        // to four bytes; schema copies retain legacy ten-byte widths.
        FOREACH VAR fld IN aFields
            IF fld:IsNullable
                NullCount += 1
            ENDIF
            IF fld:IsVarLength
                NullCount += 1
            ENDIF
            IF String.Compare(fld:Name, _NULLFLAGS, TRUE) == 0
                nullFld := fld
                fld:Name := _NULLFLAGS
            ENDIF
        NEXT
        IF nullFld != NULL
            LOCAL nLen AS LONG
            nLen := NullCount / 8
            IF NullCount %8 != 0
                nLen += 1
            ENDIF
            nullFld:Length := (BYTE) nLen
        ENDIF
        // AddField assigns each nullable/variable-length bit while the base
        // CreateFields implementation builds the field list. NullCount above
        // is only used to size the _NullFlags field; starting the running
        // counter here at the total would offset every assigned bit and can
        // make it exceed the allocated bitmap.
        SELF:_NullCount := 0
        lOk := super:CreateFields(aFields)
        RETURN lOk

    OVERRIDE PROPERTY FieldCount AS LONG
        GET
            // Exclude the _NullColumn
            LOCAL ret := 0 AS LONG
            IF SELF:_Fields != NULL
                ret := SELF:_Fields:Length
                IF SELF:_NullColumn != NULL
                    ret -= 1
                ENDIF
            ENDIF
            RETURN ret
        END GET
    END PROPERTY

    PROTECTED OVERRIDE METHOD _determineCodePage() AS VOID
        SELF:_Ansi := TRUE
        var codePage := CodePageExtensions.ToCodePage( SELF:_Header:CodePage )
        SELF:_Encoding := System.Text.Encoding.GetEncoding( codePage )
        SELF:_OemConvert := FALSE

    OVERRIDE METHOD Open ( info AS DbOpenInfo) AS LOGIC
        LOCAL lOk AS LOGIC
        LOCAL lOld AS LOGIC
        // Delay auto open until after we have read the DBC name and we have read the long fieldnames
        lOld := XSharp.RuntimeState.AutoOpen
        XSharp.RuntimeState.AutoOpen := FALSE
        SELF:_NullCount := 0
        SELF:_defaultColumns := NULL
        SELF:RecordRuleProperties := NULL
        SELF:_ruleBlocks := NULL
        SELF:_predicates := NULL
        SELF:oDbcTable := NULL
        SELF:_restrictInsert := NULL
        SELF:_restrictUpdate := NULL
        SELF:_restrictDelete := NULL
        SELF:_riInsertTrigger := FALSE
        SELF:_riUpdateTrigger := FALSE
        SELF:_defaultBlocks := NULL
        VAR session := VfpTransactionManager.CurrentSession
        IF session != NULL
            VAR candidatePath := info:FullName
            IF String.IsNullOrEmpty(Path.GetExtension(candidatePath))
                candidatePath := Path.ChangeExtension(candidatePath, _Extension)
            ENDIF
            IF session:TryGetParticipant(candidatePath, OUT VAR participant) .AND. ;
               participant IS VfpTransactionTable VAR existingTxn .AND. ;
               (!info:Shared .OR. existingTxn:HasExclusiveDetachedOwner())
                IF existingTxn:HasRebuiltIndexes
                    XSharp.RuntimeState.AutoOpen := lOld
                    SELF:_dbfError(ERDD.SHARED, Gencode.EG_SHARED)
                    RETURN FALSE
                ENDIF
                existingTxn:ReleaseDetachedForExclusiveReopen()
            ENDIF
        ENDIF
        lOk := SUPER:Open(info)
        SELF:_lockScheme:Initialize( DbfLockingModel.FoxPro )
        XSharp.RuntimeState.AutoOpen := lOld
        IF lOk
            IF SELF:_Header:Version:IsVfp()
                SELF:_ReadDbcInfo()
            ENDIF
            info:RestoreCursorSchema?:Invoke(SELF)
            info:RestoreCursorSchema := NULL
            IF info:CursorCandidateTags != NULL .AND. info:CursorCandidateTags:Count != 0
                SELF:OpenProductionIndex(info)
                FOREACH VAR name IN info:CursorCandidateTags
                    IF !SELF:_indexList:Bags:Any({bag => bag:Structural .AND. ;
                        bag:Tags:Any({tag => tag:Candidate .AND. String.Equals(tag:OrderName, name, StringComparison.OrdinalIgnoreCase)})})
                        THROW Error{"Could not restore cursor key " + name}
                    ENDIF
                NEXT
            ELSEIF XSharp.RuntimeState.AutoOpen
                SELF:OpenProductionIndex(info)
                IF RuntimeState.LastRddError != NULL
                    lOk := FALSE
                ENDIF
            ENDIF
            IF SELF:GetActiveTxnTable(FALSE) != NULL
                SELF:RefreshAfterTransactionChange()
            ENDIF
            SELF:GoTop()
        ENDIF
        RETURN lOk

    OVERRIDE METHOD FieldName(nFldPos AS INT) AS STRING
        IF SELF:_FieldIndexValidate(nFldPos)
            VAR field := SELF:_Fields[nFldPos - 1]
            RETURN IIF(String.IsNullOrEmpty(field:Alias), field:Name, field:Alias)
        ENDIF
        RETURN String.Empty

    OVERRIDE METHOD FieldInfo(nFldPos AS LONG, nOrdinal AS LONG, oNewValue AS OBJECT) AS OBJECT
        IF nOrdinal == DbFieldInfo.DBS_PROPERTIES
            RETURN DbFieldInfo.DBS_FLAGS
        ELSEIF nOrdinal == DbFieldInfo.DBS_NAME
            RETURN SELF:FieldName((INT)nFldPos)
        ENDIF
        RETURN SUPER:FieldInfo(nFldPos, nOrdinal, oNewValue)

    PROTECTED METHOD _ReadDbcInfo() AS VOID
        LOCAL nPos := SELF:DbcPosition AS LONG
        LOCAL buffer AS BYTE[]
        buffer := BYTE[]{VFP_BACKLINKSIZE}
        SELF:DbcName := ""
        IF _oStream:SafeReadAt(nPos, buffer, buffer:Length)
            VAR cName := System.Text.Encoding.Default:GetString(buffer):Replace(e"\0","")
            IF ! String.IsNullOrEmpty(cName)
                SELF:DbcName := Path.Combine(Path.GetDirectoryName(SELF:_FileName), cName)
                SELF:_ReadDbcFieldNames()
            ENDIF
        ENDIF
        RETURN

    /// <summary>
    /// Writes the 262-byte DBC backlink slot in the DBF header with <paramref name="cPath"/>.
    /// Pass an empty string to zero-out the backlink (free-table mode).
    /// Implements <see cref="IVfpLinked.WriteBacklink"/>.
    /// </summary>
    PUBLIC METHOD WriteBacklink(cPath AS STRING) AS VOID
        LOCAL nPos   := SELF:DbcPosition AS LONG
        LOCAL buffer := BYTE[]{VFP_BACKLINKSIZE} AS BYTE[]
        IF ! String.IsNullOrEmpty(cPath)
            LOCAL bName := System.Text.Encoding.Default:GetBytes(cPath) AS BYTE[]
            System.Array.Copy(bName, buffer, Math.Min(bName:Length, VFP_BACKLINKSIZE - 1))
        ENDIF
        _oStream:SafeWriteAt(nPos, buffer, buffer:Length)
        // Update the in-memory DBC path so subsequent reads are consistent
        IF String.IsNullOrEmpty(cPath)
            SELF:DbcName := ""
        ELSE
            SELF:DbcName := System.IO.Path.GetFullPath( ;
                System.IO.Path.Combine(System.IO.Path.GetDirectoryName(SELF:_FileName), cPath))
        ENDIF
        RETURN

    /// <summary>
    /// Returns a relative path from <paramref name="cFromFile"/> to <paramref name="cToFile"/>
    /// when both files share the same directory; otherwise returns the absolute path of
    /// <paramref name="cToFile"/>.
    /// </summary>
    PUBLIC STATIC METHOD MakeRelativePath(cFromFile AS STRING, cToFile AS STRING) AS STRING
        LOCAL fromDir := System.IO.Path.GetDirectoryName( ;
                            System.IO.Path.GetFullPath(cFromFile)) AS STRING
        LOCAL toFull  := System.IO.Path.GetFullPath(cToFile) AS STRING
        LOCAL toDir   := System.IO.Path.GetDirectoryName(toFull) AS STRING
        IF String.Compare(fromDir, toDir, StringComparison.OrdinalIgnoreCase) == 0
            // Same directory — store just the filename (VFP default behaviour)
            RETURN System.IO.Path.GetFileName(toFull)
        ENDIF
        // Different directories — store full absolute path
        RETURN toFull

    PROTECTED METHOD _ReadDbcFieldNames() AS VOID
        local cDbcFile as STRING
        cDbcFile := SELF:DbcName
        IF !System.IO.Path.IsPathRooted(cDbcFile)
            VAR cPath := System.IO.Path.GetDirectoryName(SELF:FileName)
            cDbcFile := System.IO.Path.Combine(cPath, cDbcFile)
        ENDIF
        // Check if the DBC is already open in DbcManager before trying to open the file.
        // Opening it again would conflict with an exclusively-locked DBC in DbcDataSession
        // (the structural .DCX is opened with FileShare.None and can't be reopened).
        VAR oDb := Dbc.FindDatabase(cDbcFile)
        IF oDb == NULL
            Dbc.Open(cDbcFile, TRUE, TRUE, FALSE)
            oDb := Dbc.FindDatabase(cDbcFile)
        ENDIF
        IF oDb != NULL
            var base := System.IO.Path.GetFileNameWithoutExtension(SELF:FileName)
            var oTable := oDb:FindTable(System.IO.Path.GetFileName(base))
            IF oTable == NULL .AND. !String.IsNullOrEmpty(SELF:Alias)
                oTable := oDb:FindTable(SELF:Alias)
            ENDIF
            IF oTable != NULL
                SELF:oDbcTable := oTable
                SELF:RecordRuleProperties := oTable:Properties
                SELF:LoadRiRules(oTable)
                // assign aliases
                IF SELF:FieldCount == oTable:Fields:Count
                    LOCAL nPos AS LONG
                    FOR nPos := 1 TO SELF:FieldCount
                        LOCAL oColumn AS DbfColumn
                        VAR oField := oTable:Fields[nPos-1]
                        oColumn := SELF:_GetColumn(nPos) ASTYPE DbfColumn
                        IF oField:HasProperties
                            oColumn:Properties  := oField:Properties
                        ENDIF
                        oColumn:Alias       := oField:ObjectName
                        oColumn:ColumnName  := oField:ObjectName
                        IF String.Compare(oColumn:Name, oColumn:Alias, TRUE) != 0
                            // We add the alias as alternative to the fieldname.
                            // As a result we can call FieldIndex with the alias AND the fieldName
                            SELF:_fieldNames:Add(oColumn:Alias:ToUpper(), nPos-1)
                        ENDIF
                    NEXT
                ENDIF
            ENDIF
        ENDIF
        // Clear any error set during DBC lookup (failed Dbc.Open or LoadChildren).
        // We must not let it bleed into the OpenProductionIndex error-check in
        // DBFVFP.Open / DBFCDX.Open — reading long field names is best-effort.
        RuntimeState.LastRddError := NULL


    /// <inheritdoc />
    OVERRIDE METHOD AddField(info AS RddFieldInfo) AS LOGIC
        LOCAL isOk AS LOGIC
        isOk := SUPER:AddField( info )
        IF String.Compare(info:Name, _NULLFLAGS,TRUE) == 0 .AND. info IS DbfNullColumn VAR dbfnc
            SELF:_NullColumn := dbfnc
        ENDIF
        IF info IS DbfColumn VAR column
            // In FoxPro tables the special _NullFlags field contains information
            // about if a field is nullable or (for variable length fields) if the length is stored
            // in the last byte of the field
            // For variable length fields the length bit precedes the null bit
            IF column:IsVarLength
                column:LengthBit := SELF:_NullCount++
            ENDIF
            IF column:IsNullable
                column:NullBit := SELF:_NullCount++
            ENDIF
        ENDIF
        RETURN isOk

    OVERRIDE METHOD Info(nOrdinal AS INT, oNewValue AS OBJECT) AS OBJECT
        LOCAL oResult AS OBJECT
        oResult := NULL
        BEGIN SWITCH nOrdinal
        CASE DbInfo.DBI_ISTEMPORARY
            oResult := SELF:DeleteOnClose
            IF oNewValue IS LOGIC VAR lValue
                SELF:DeleteOnClose := lValue
            ENDIF
        OTHERWISE
            oResult := SUPER:Info(nOrdinal, oNewValue)
        END SWITCH
        RETURN oResult

    OVERRIDE PROTECTED METHOD _calculateRecCount() AS DWORD
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN SELF:_RecCount
        ENDIF
        USING VAR lease := operation
        VAR txn := SELF:GetActiveTxnTable(FALSE)
        IF txn != NULL .AND. txn:HasStagedRecCount
            RETURN txn:StagedRecCount
        ENDIF
        RETURN SUPER:_calculateRecCount()

    OVERRIDE PROTECTED METHOD _UpdateRecCount(nCount AS DWORD) AS LOGIC
        VAR txn := SELF:GetActiveTxnTable(TRUE)
        IF txn != NULL
            IF !SELF:_CheckReadOnlyWrite()
                RETURN FALSE
            ENDIF
            txn:StageRecCount(nCount, SUPER:_calculateRecCount(), VfpTransactionManager.CurrentLevel)
            SELF:_RecCount := nCount
            RETURN TRUE
        ENDIF
        RETURN SUPER:_UpdateRecCount(nCount)

    OVERRIDE PROTECTED METHOD _putEndOfFileMarker() AS LOGIC
        IF SELF:GetActiveTxnTable(FALSE) != NULL
            RETURN TRUE
        ENDIF
        RETURN SUPER:_putEndOfFileMarker()

    INTERNAL OVERRIDE METHOD IsLiveRecord(record AS DWORD) AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF SELF:_Hot .AND. SELF:_RecNo == record
            RETURN !SELF:_Deleted
        ENDIF
        VAR txn := SELF:GetActiveTxnTable(FALSE)
        IF txn != NULL .AND. txn:TryGetRecord(record, OUT VAR staged)
            RETURN staged[0] != (BYTE)c'*'
        ENDIF
        RETURN SUPER:IsLiveRecord(record)

    OVERRIDE METHOD Flush() AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF SELF:GetActiveTxnTable(FALSE) != NULL
            RETURN SELF:GoCold()
        ENDIF
        RETURN SUPER:Flush()

    PRIVATE METHOD CheckRecoveryPending() AS LOGIC
        VAR transaction := VfpTransactionManager.CurrentSession
        IF transaction != NULL .AND. transaction:RecoveryPending
            SELF:_dbfError(NULL, 1593u, Gencode.EG_UNSUPPORTED, "Transaction recovery requires ROLLBACK.", FALSE)
            RETURN TRUE
        ENDIF
        RETURN FALSE

    OVERRIDE METHOD GoHot() AS LOGIC
        IF SELF:CheckRecoveryPending()
            RETURN FALSE
        ENDIF
        LOCAL ok := SUPER:GoHot() AS LOGIC
        IF ok .AND. SELF:Shared .AND. SELF:IsParticipatingInTransaction
            VAR txn := SELF:GetActiveTxnTable(TRUE)
            IF txn != NULL .AND. !SELF:_fLocked .AND. SELF:_Locks:Contains(SELF:RecNo)
                txn:AdoptRecordLock(SELF, SELF:RecNo)
            ENDIF
        ENDIF
        RETURN ok

    OVERRIDE PROTECTED METHOD _AdoptTransactionAppendLocks(newRecno AS DWORD, ownsRecordLock AS LOGIC) AS VOID
        IF SELF:Shared .AND. SELF:IsParticipatingInTransaction
            VAR txn := SELF:GetActiveTxnTable(TRUE)
            IF txn != NULL
                IF SELF:_HeaderLocked
                    txn:AdoptHeaderLock(SELF)
                ENDIF
                IF ownsRecordLock .OR. SELF:_Locks:Contains(newRecno)
                    txn:AdoptRecordLock(SELF, newRecno)
                ENDIF
            ENDIF
        ENDIF
        RETURN

    OVERRIDE PROTECTED METHOD _HasTransactionRecordLock(recordNbr AS DWORD) AS LOGIC
        VAR txn := SELF:GetActiveTxnTable(FALSE)
        RETURN txn != NULL .AND. txn:HasRecordLock(recordNbr)

    OVERRIDE PROTECTED METHOD _OnBeforeUnlockRecord(recordNbr AS DWORD) AS LOGIC
        VAR txn := SELF:GetActiveTxnTable(FALSE)
        IF txn != NULL .AND. txn:HasRecordLock(recordNbr)
            RETURN FALSE
        ENDIF
        RETURN TRUE

    OVERRIDE PROTECTED METHOD _HasTransactionHeaderLock() AS LOGIC
        VAR txn := SELF:GetActiveTxnTable(FALSE)
        RETURN txn != NULL .AND. txn:HasHeaderLock

    OVERRIDE PROTECTED METHOD _OnBeforeUnlockHeader() AS LOGIC
        VAR txn := SELF:GetActiveTxnTable(FALSE)
        IF txn != NULL .AND. txn:HasHeaderLock
            RETURN FALSE
        ENDIF
        RETURN TRUE

    OVERRIDE METHOD HeaderLock(lockMode AS DbLockMode) AS LOGIC
        IF lockMode == DbLockMode.Lock .AND. !SELF:_HeaderLocked
            IF SELF:_HasTransactionHeaderLock()
                SELF:_HeaderLocked := TRUE
                RETURN TRUE
            ENDIF
            SELF:_HeaderLocked := SELF:_tryLock(SELF:_lockScheme:Offset, 1, FALSE)
            RETURN SELF:_HeaderLocked
        ENDIF
        RETURN SUPER:HeaderLock(lockMode)

    OVERRIDE PROTECTED METHOD _readRecord() AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        LOCAL lOk AS LOGIC
        LOCAL lMustReadNull AS LOGIC
        lMustReadNull := ! SELF:_BufferValid
        IF lMustReadNull .AND. !SELF:EoF .AND. SELF:RecNo <= SELF:_RecCount
            VAR txn := SELF:GetActiveTxnTable(FALSE)
            IF txn != NULL .AND. txn:TryGetRecord(SELF:_RecNo, OUT VAR staged)
                Array.Copy(staged, SELF:_RecordBuffer, SELF:_RecordLength)
                SELF:_BufferValid := TRUE
                SELF:_isValid := TRUE
                SELF:_Deleted := (SELF:_RecordBuffer[0] == (BYTE)c'*')
                IF SELF:_NullColumn != NULL
                    SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
                ENDIF
                RETURN TRUE
            ENDIF
        ENDIF
        lOk := SUPER:_readRecord()
        IF lOk .AND. SELF:_NullColumn != NULL .AND. lMustReadNull
            SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
        ENDIF
        RETURN lOk

    OVERRIDE METHOD AppendWithSuppliedFields(lReleaseLock AS LOGIC, supplied AS System.Predicate<INT>) AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF SELF:CheckRecoveryPending()
            RETURN FALSE
        ENDIF
        IF SELF:_ruleBuffer != NULL .OR. SELF:_validatingRule
            THROW Error{"Recursive append in a CHECK rule"}
        ENDIF
        RETURN SELF:AppendWithTransactionCheckpoint(lReleaseLock, supplied)

    PROTECTED OVERRIDE METHOD _ApplyAppendDefaults(buffer AS BYTE[], supplied AS System.Predicate<INT>) AS BYTE[]
        IF SELF:HasWriteRules
            RETURN SELF:PrepareCheckedAppend(buffer)
        ENDIF
        IF SELF:_defaultColumns == NULL
            SELF:_defaultColumns := SELF:_Fields:OfType<DbfColumn>():Where({ column => ;
                !(column IS DbfAutoIncrementColumn) .AND. !String.IsNullOrEmpty(column:DefaultValue) }):ToArray()
            IF SELF:_defaultColumns:Length != 0
                SELF:_defaultBlocks := ICodeblock[]{SELF:_defaultColumns:Length}
            ENDIF
        ENDIF
        IF SELF:_defaultColumns:Length == 0
            RETURN buffer
        ENDIF
        LOCAL result := buffer AS BYTE[]
        LOCAL memoBlocks := NULL AS List<INT>
        VAR workareas := RuntimeState.DataSession
        VAR previousArea := workareas:CurrentWorkareaNO
        TRY
            FOR LOCAL index := 0 AS INT TO SELF:_defaultColumns:Length - 1
                VAR column := SELF:_defaultColumns[index]
                IF supplied != NULL .AND. supplied:Invoke(column:Ordinal)
                    LOOP
                ENDIF
                VAR block := SELF:_defaultBlocks[index]
                IF block == NULL
                    block := SELF:Compile(column:DefaultValue)
                    IF block == NULL
                        THROW Error{"Invalid default expression for " + column:Name}
                    ENDIF
                    SELF:_defaultBlocks[index] := block
                ENDIF
                VAR value := SELF:EvalBlock(block)
                IF Object.ReferenceEquals(result, buffer)
                    result := (BYTE[])buffer:Clone()
                ENDIF
                IF SELF:_NullColumn != NULL
                    SELF:_NullColumn:GetValue(result)
                ENDIF
                IF column:IsMemo .AND. value != NULL .AND. value != DBNull.Value
                    value := SELF:AllocateStagedMemo(column, value, REF memoBlocks)
                ENDIF
                IF !column:PutValue(value, result)
                    THROW Error{"Could not apply default to " + column:Name}
                ENDIF
                IF SELF:_NullColumn != NULL
                    SELF:_NullColumn:PutValue(0, result)
                    SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
                ENDIF
            NEXT
            IF SELF:_NullColumn != NULL .AND. !Object.ReferenceEquals(result, buffer)
                SELF:_NullColumn:GetValue(result)
            ENDIF
            IF memoBlocks != NULL .AND. SELF:IsParticipatingInTransaction
                VAR txn := SELF:GetActiveTxnTable(TRUE)
                IF txn != NULL
                    VAR level := VfpTransactionManager.CurrentLevel
                    FOREACH VAR blockNumber IN memoBlocks
                        txn:TrackAllocatedMemo(blockNumber, level)
                    NEXT
                ENDIF
            ENDIF
            RETURN result
        CATCH
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
            ENDIF
            IF memoBlocks != NULL .AND. SELF:_Memo IS FPTMemo VAR memo
                FOREACH VAR blockNumber IN memoBlocks
                    memo:DeleteBlock(blockNumber)
                NEXT
            ENDIF
            THROW
        FINALLY
            workareas:CurrentWorkareaNO := previousArea
        END TRY

    PUBLIC PROPERTY HasWriteRules AS LOGIC
        GET
            SELF:EnsureStructuralIndex()
            IF !SELF:_hasWriteRules:HasValue
                SELF:_hasWriteRules := !String.IsNullOrWhiteSpace(SELF:RecordRuleProperties?:GetValue<STRING>(DatabasePropertyType.RuleExpression)) .OR. ;
                    (SELF:_Fields != NULL .AND. SELF:_Fields:Any({ field => field != NULL .AND. !String.IsNullOrWhiteSpace(field:RuleExpression) }))
            ENDIF
            RETURN SELF:_hasWriteRules:Value .OR. SELF:_riInsertTrigger .OR. SELF:_riUpdateTrigger .OR. SELF:_restrictUpdate != NULL .OR. SELF:CandidateBag() != NULL
        END GET
    END PROPERTY

    OVERRIDE METHOD Append(lReleaseLock AS LOGIC) AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF SELF:CheckRecoveryPending()
            RETURN FALSE
        ENDIF
        IF SELF:_ruleBuffer != NULL .OR. SELF:_validatingRule
            THROW Error{"Recursive append in a CHECK rule"}
        ENDIF
        RETURN SELF:AppendWithTransactionCheckpoint(lReleaseLock, NULL)

    PUBLIC METHOD AppendValues(assignments AS System.Action) AS LOGIC
        IF SELF:_ruleBuffer != NULL .OR. SELF:_appendValues != NULL
            THROW Error{"Recursive append in a CHECK rule"}
        ENDIF
        SELF:_appendValues := Dictionary<INT,OBJECT>{}
        TRY
            assignments()
            RETURN SELF:AppendWithTransactionCheckpoint(TRUE, NULL)
        FINALLY
            SELF:_appendValues := NULL
        END TRY

    PRIVATE METHOD AppendWithTransactionCheckpoint(releaseLock AS LOGIC, supplied AS System.Predicate<INT>) AS LOGIC
        IF !SELF:IsParticipatingInTransaction
            RETURN SELF:_AppendRecord(releaseLock, supplied)
        ENDIF
        IF !SELF:GoCold()
            RETURN FALSE
        ENDIF
        VAR transaction := SELF:GetActiveTxnTable(TRUE)
        VAR ownsScope := transaction:BeginOperation()
        VAR saved := SELF:_CaptureReplaySnapshot()
        LOCAL accepted := FALSE AS LOGIC
        TRY
            accepted := SELF:_AppendRecord(releaseLock, supplied) .AND. SELF:GoCold()
            RETURN accepted
        FINALLY
            IF ownsScope
                transaction:FinishOperation(accepted)
                IF !accepted
                    SELF:_Hot := FALSE
                    SELF:_NewRecord := FALSE
                    SELF:_RecCount := SELF:_calculateRecCount()
                    SELF:_RestoreRecordBufferAfterReplay(saved)
                ENDIF
            ENDIF
        END TRY

    PRIVATE METHOD PrepareCheckedAppend(buffer AS BYTE[]) AS BYTE[]
        SELF:_ruleBuffer := (BYTE[])buffer:Clone()
        TRY
            FOR LOCAL index := 1 AS INT TO SELF:FieldCount
                VAR column := (DbfColumn)SELF:_Fields[index - 1]
                IF SELF:_appendValues != NULL .AND. SELF:_appendValues:TryGetValue(index, OUT VAR value)
                    SELF:StageRuleValue(column, value)
                ELSEIF !(column IS DbfAutoIncrementColumn) .AND. !String.IsNullOrWhiteSpace(column:DefaultValue)
                    SELF:StageRuleValue(column, SELF:EvalRuleExpression(column:DefaultValue))
                ENDIF
                SELF:CheckRule(column:RuleExpression, column:RuleText, column:ColumnName, 1582u)
            NEXT
            SELF:CheckRecordRule()
            SELF:ValidateCandidateKeys(0)
            SELF:ValidateRestrictInsert(FALSE)
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(SELF:_ruleBuffer)
            ENDIF
            IF SELF:_newMemoBlocks != NULL .AND. SELF:IsParticipatingInTransaction
                VAR txn := SELF:GetActiveTxnTable(TRUE)
                IF txn != NULL
                    VAR level := VfpTransactionManager.CurrentLevel
                    FOREACH VAR blockNumber IN SELF:_newMemoBlocks
                        txn:TrackAllocatedMemo(blockNumber, level)
                    NEXT
                ENDIF
            ENDIF
            RETURN SELF:_ruleBuffer
        CATCH
            SELF:ReleaseRuleMemoBlocks(FALSE)
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
            ENDIF
            THROW
        FINALLY
            SELF:_ruleBuffer := NULL
            SELF:_newMemoBlocks := NULL
            SELF:_oldMemoBlocks := NULL
        END TRY

    PRIVATE METHOD EvalRuleExpression(expression AS STRING) AS OBJECT
        IF SELF:_ruleBlocks == NULL
            SELF:_ruleBlocks := Dictionary<STRING,ICodeblock>{StringComparer.Ordinal}
        ENDIF
        IF !SELF:_ruleBlocks:TryGetValue(expression, OUT VAR block)
            block := SELF:Compile(expression)
            IF block == NULL
                THROW Error{"Invalid CHECK or DEFAULT expression: " + expression}
            ENDIF
            SELF:_ruleBlocks:Add(expression, block)
        ENDIF
        VAR areas := RuntimeState.DataSession
        VAR previous := areas:CurrentWorkareaNO
        SELF:_validatingRule := TRUE
        TRY
            RETURN SELF:EvalBlock(block)
        FINALLY
            SELF:_validatingRule := FALSE
            areas:CurrentWorkareaNO := previous
        END TRY

    PRIVATE METHOD CheckRule(expression AS STRING, errorExpression AS STRING, name AS STRING, code AS DWORD) AS VOID
        IF String.IsNullOrWhiteSpace(expression)
            RETURN
        ENDIF
        VAR result := SELF:EvaluateCheckPredicate(expression)
        IF result == DBNull.Value .OR. (result IS LOGIC VAR passed .AND. passed)
            RETURN
        ENDIF
        LOCAL message := "CHECK rule failed for " + name AS STRING
        IF !String.IsNullOrWhiteSpace(errorExpression) .AND. SELF:EvalRuleExpression(errorExpression) IS STRING VAR customMessage
            message := customMessage
        ENDIF
        VAR failure := Error{message}
        failure:SubCode := code
        THROW failure

    PRIVATE METHOD EvaluateCheckPredicate(expression AS STRING) AS OBJECT
        IF VfpRuleEvaluation.CompilePredicate == NULL
            RETURN SELF:EvalRuleExpression(expression)
        ENDIF
        VAR areas := RuntimeState.DataSession
        VAR previous := areas:CurrentWorkareaNO
        SELF:_validatingRule := TRUE
        TRY
            areas:CurrentWorkareaNO := SELF:Area
            IF SELF:_predicates == NULL
                SELF:_predicates := Dictionary<STRING,Func<OBJECT>>{StringComparer.Ordinal}
            ENDIF
            IF !SELF:_predicates:TryGetValue(expression, OUT VAR predicate)
                predicate := VfpRuleEvaluation.CompilePredicate:Invoke(expression)
                SELF:_predicates:Add(expression, predicate)
            ENDIF
            RETURN predicate:Invoke()
        FINALLY
            SELF:_validatingRule := FALSE
            areas:CurrentWorkareaNO := previous
        END TRY

    PRIVATE METHOD CheckRecordRule() AS VOID
        VAR properties := SELF:RecordRuleProperties
        IF properties != NULL
            SELF:CheckRule(properties:GetValue<STRING>(DatabasePropertyType.RuleExpression), ;
                properties:GetValue<STRING>(DatabasePropertyType.RuleText), SELF:Alias, 1583u)
        ENDIF
        RETURN

    OVERRIDE METHOD GetValue(nFldPos AS LONG) AS OBJECT
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN NULL
        ENDIF
        USING VAR lease := operation
        IF SELF:_ruleBuffer == NULL
            RETURN SUPER:GetValue(nFldPos)
        ENDIF
        VAR column := SELF:_GetColumn(nFldPos) ASTYPE DbfColumn
        IF column == NULL
            RETURN NULL
        ENDIF
        IF SELF:_NullColumn != NULL
            SELF:_NullColumn:GetValue(SELF:_ruleBuffer)
        ENDIF
        VAR value := column:GetValue(SELF:_ruleBuffer)
        IF column:IsMemo .AND. value IS LONG VAR block
            IF block > 0 .AND. SELF:_Memo IS FPTMemo VAR memo
                RETURN memo:DecodeValue(memo:_area:GetBlock(block))
            ENDIF
            RETURN column:BlankValue()
        ENDIF
        RETURN value

    PRIVATE METHOD StageRuleValue(column AS DbfColumn, value AS OBJECT) AS VOID
        IF SELF:_NullColumn != NULL
            SELF:_NullColumn:GetValue(SELF:_ruleBuffer)
        ENDIF
        IF column:IsMemo
            IF column:GetValue(SELF:_ruleBuffer) IS LONG VAR previous .AND. previous > 0
                IF SELF:_oldMemoBlocks == NULL
                    SELF:_oldMemoBlocks := HashSet<INT>{}
                ENDIF
                SELF:_oldMemoBlocks:Add(previous)
            ENDIF
            IF value != NULL .AND. value != DBNull.Value
                value := SELF:AllocateStagedMemo(column, value, REF SELF:_newMemoBlocks)
            ENDIF
        ENDIF
        IF !column:PutValue(value, SELF:_ruleBuffer)
            THROW Error{"Could not write " + column:Name}
        ENDIF
        IF SELF:_NullColumn != NULL
            SELF:_NullColumn:PutValue(0, SELF:_ruleBuffer)
        ENDIF
        RETURN

    PRIVATE METHOD AllocateStagedMemo(column AS DbfColumn, value AS OBJECT, blocks REF List<INT>) AS INT
        IF !(SELF:_Memo IS FPTMemo VAR memo) .OR. !memo:IsOpen
            THROW Error{"Could not write memo " + column:Name}
        ENDIF
        VAR bytes := IIF(column:IsBinary, (BYTE[])value, memo:EncodeValue(value))
        // Preserve the published row's memo until this write passes validation.
        VAR block := memo:_area:PutBlock(0, bytes)
        IF block <= 0
            THROW Error{"Could not write memo " + column:Name}
        ENDIF
        IF blocks == NULL
            blocks := List<INT>{}
        ENDIF
        blocks:Add(block)
        RETURN block

    PRIVATE METHOD ReleaseRuleMemoBlocks(committed AS LOGIC) AS VOID
        IF SELF:_Memo IS FPTMemo VAR memo
            IF committed .AND. SELF:_oldMemoBlocks != NULL
                IF SELF:IsParticipatingInTransaction
                    VAR txn := SELF:GetActiveTxnTable(TRUE)
                    IF txn != NULL
                        VAR level := VfpTransactionManager.CurrentLevel
                        IF SELF:_newMemoBlocks != NULL
                            FOREACH VAR block IN SELF:_newMemoBlocks
                                txn:TrackAllocatedMemo(block, level)
                            NEXT
                        ENDIF
                        FOREACH VAR block IN SELF:_oldMemoBlocks
                            txn:TrackReplacedMemo(block, level)
                        NEXT
                        RETURN
                    ENDIF
                ENDIF
                FOREACH VAR block IN SELF:_oldMemoBlocks
                    memo:DeleteBlock(block)
                NEXT
            ELSEIF committed .AND. SELF:_newMemoBlocks != NULL .AND. SELF:IsParticipatingInTransaction
                VAR txn := SELF:GetActiveTxnTable(TRUE)
                IF txn != NULL
                    VAR level := VfpTransactionManager.CurrentLevel
                    FOREACH VAR block IN SELF:_newMemoBlocks
                        txn:TrackAllocatedMemo(block, level)
                    NEXT
                ENDIF
            ELSEIF !committed .AND. SELF:_newMemoBlocks != NULL
                FOREACH VAR block IN SELF:_newMemoBlocks
                    memo:DeleteBlock(block)
                NEXT
            ENDIF
        ENDIF
        RETURN

    OVERRIDE METHOD PutValue(nFldPos AS LONG, value AS OBJECT) AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF SELF:CheckRecoveryPending()
            RETURN FALSE
        ENDIF
        IF SELF:_validatingRule
            THROW Error{"A CHECK rule cannot write its own record"}
        ENDIF
        IF SELF:_ruleBuffer == NULL
            IF SELF:_appendValues != NULL
                SELF:_appendValues[(INT)nFldPos] := value
                RETURN TRUE
            ENDIF
            IF SELF:HasWriteRules .AND. !SELF:EoF
                RETURN SELF:EditRecord({ => SELF:PutValue(nFldPos, value) })
            ENDIF
            IF !SELF:EoF .AND. SELF:HasMemo .AND. SELF:IsParticipatingInTransaction
                VAR memoColumn := SELF:_GetColumn(nFldPos) ASTYPE DbfColumn
                IF memoColumn != NULL .AND. memoColumn:IsMemo
                    RETURN SELF:PutMemoInTransaction(memoColumn, value)
                ENDIF
            ENDIF
            RETURN SUPER:PutValue(nFldPos, value)
        ENDIF
        VAR column := SELF:_GetColumn(nFldPos) ASTYPE DbfColumn
        IF column == NULL
            RETURN FALSE
        ENDIF
        VAR previous := SELF:GetValue(nFldPos)
        SELF:StageRuleValue(column, value)
        IF !Object.Equals(previous, SELF:GetValue(nFldPos))
            SELF:CheckRule(column:RuleExpression, column:RuleText, column:ColumnName, 1582u)
        ENDIF
        RETURN TRUE

    PRIVATE METHOD PutMemoInTransaction(column AS DbfColumn, value AS OBJECT) AS LOGIC
        IF !SELF:_CheckReadOnlyWrite()
            RETURN FALSE
        ENDIF
        SELF:ForceRel()
        IF !SELF:_readRecord()
            RETURN FALSE
        ENDIF
        IF !SELF:_Hot .AND. !SELF:GoHot()
            RETURN FALSE
        ENDIF
        VAR txn := SELF:GetActiveTxnTable(TRUE)
        VAR level := VfpTransactionManager.CurrentLevel
        VAR oldValue := column:GetValue(SELF:_RecordBuffer)
        LOCAL newBlock := 0 AS INT
        LOCAL replacement := NULL AS OBJECT
        IF value != NULL .AND. value != DBNull.Value
            IF !(value IS STRING VAR text .AND. text:Length == 0)
                LOCAL allocated := NULL AS List<INT>
                newBlock := SELF:AllocateStagedMemo(column, value, REF allocated)
            ENDIF
            replacement := newBlock
        ENDIF
        RETURN SELF:StageMemoPointer(column, replacement, oldValue, newBlock, txn, level)

    PRIVATE METHOD StageMemoPointer(column AS DbfColumn, replacement AS OBJECT, oldValue AS OBJECT, ;
        newBlock AS INT, txn AS VfpTransactionTable, level AS INT) AS LOGIC
        IF !column:PutValue(replacement, SELF:_RecordBuffer)
            IF newBlock > 0 .AND. SELF:_Memo IS FPTMemo VAR memo
                memo:DeleteBlock(newBlock)
            ENDIF
            RETURN FALSE
        ENDIF
        IF txn != NULL
            txn:TrackAllocatedMemo(newBlock, level)
            IF oldValue IS LONG VAR oldBlock
                txn:TrackReplacedMemo(oldBlock, level)
            ENDIF
        ENDIF
        RETURN TRUE

    OVERRIDE METHOD PutValueFile(nFldPos AS LONG, fileName AS STRING) AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF SELF:CheckRecoveryPending()
            RETURN FALSE
        ENDIF
        IF SELF:IsParticipatingInTransaction .AND. !SELF:EoF .AND. SELF:_Memo IS FPTMemo VAR memo .AND. memo:IsOpen
            IF !SELF:_CheckReadOnlyWrite()
                RETURN FALSE
            ENDIF
            VAR column := SELF:_GetColumn(nFldPos) ASTYPE DbfColumn
            IF column != NULL .AND. column:IsMemo
                SELF:ForceRel()
                IF !SELF:_readRecord()
                    RETURN FALSE
                ENDIF
                IF !SELF:_Hot .AND. !SELF:GoHot()
                    RETURN FALSE
                ENDIF
                VAR txn := SELF:GetActiveTxnTable(TRUE)
                VAR level := VfpTransactionManager.CurrentLevel
                VAR oldValue := column:GetValue(SELF:_RecordBuffer)
                VAR newBlock := memo:_area:ReadBlockFromFile(0, fileName)
                IF newBlock < 0
                    RETURN FALSE
                ENDIF
                RETURN SELF:StageMemoPointer(column, newBlock, oldValue, newBlock, txn, level)
            ENDIF
        ENDIF
        RETURN SUPER:PutValueFile(nFldPos, fileName)

    PUBLIC METHOD EditRecord(assignments AS System.Action) AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF SELF:_ruleBuffer != NULL .OR. SELF:_validatingRule
            THROW Error{"Recursive record edit in a CHECK rule"}
        ENDIF
        IF SELF:EoF
            assignments()
            RETURN TRUE
        ENDIF
        IF !SELF:GoCold() .OR. !SELF:_readRecord()
            RETURN FALSE
        ENDIF
        SELF:_ruleBuffer := (BYTE[])SELF:_RecordBuffer:Clone()
        LOCAL committed := FALSE AS LOGIC
        LOCAL publishing := FALSE AS LOGIC
        VAR transactionRecord := IIF(SELF:IsParticipatingInTransaction, SELF:_CaptureReplaySnapshot(), NULL)
        LOCAL indexWrite := NULL AS IDisposable
        TRY
            assignments()
            IF Enumerable.SequenceEqual<BYTE>(SELF:_RecordBuffer, SELF:_ruleBuffer)
                RETURN TRUE
            ENDIF
            SELF:CheckRecordRule()
            indexWrite := SELF:_BeginAppendIndexWrite()
            SELF:ValidateCandidateKeys(SELF:RecNo)
            SELF:ValidateRestrictInsert(TRUE)
            SELF:ValidateParentRestriction(SELF:_restrictUpdate, TRUE)
            VAR candidate := SELF:_ruleBuffer
            SELF:_ruleBuffer := NULL
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
            ENDIF
            IF !SELF:GoHot()
                RETURN FALSE
            ENDIF
            publishing := TRUE
            Array.Copy(candidate, SELF:_RecordBuffer, candidate:Length)
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(candidate)
            ENDIF
            committed := SELF:GoCold()
            RETURN committed
        CATCH ex AS Exception
            IF ex IS Error VAR error .AND. error:SubCode != 0
                SELF:_dbfError(ex, error:SubCode, Gencode.EG_DATATYPE, "DBFVFP.EditRecord", FALSE)
            ELSE
                SELF:_dbfError(ex, Subcodes.ERDD_DATATYPE, Gencode.EG_DATATYPE, "DBFVFP.EditRecord", FALSE)
            ENDIF
            RETURN FALSE
        FINALLY
            indexWrite?:Dispose()
            SELF:_ruleBuffer := NULL
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
            ENDIF
            IF !committed .AND. publishing .AND. transactionRecord != NULL
                SELF:_Hot := FALSE
                SELF:_RestoreRecordBufferAfterReplay(transactionRecord)
                publishing := FALSE
            ENDIF
            IF committed .OR. !publishing
                SELF:ReleaseRuleMemoBlocks(committed)
            ENDIF
            SELF:_newMemoBlocks := NULL
            SELF:_oldMemoBlocks := NULL
        END TRY

    PRIVATE METHOD LoadRiRules(table AS DbcTable) AS VOID
        VAR updateTrigger := SELF:IsBuilderTrigger(table, DatabasePropertyType.UpdateTrigger, "update")
        IF table:Relations:Any({ relation => IsRiRestrict(relation, RiInsert) })
            SELF:_riInsertTrigger := SELF:IsBuilderTrigger(table, DatabasePropertyType.InsertTrigger, "insert")
            SELF:_riUpdateTrigger := updateTrigger
            IF SELF:_riInsertTrigger .OR. SELF:_riUpdateTrigger
                SELF:_restrictInsert := table:Relations:Where({ relation => IsRiRestrict(relation, RiInsert) }):ToArray()
            ENDIF
        ENDIF
        IF updateTrigger
            SELF:_restrictUpdate := FindIncomingRestrictions(table, RiUpdate)
        ENDIF
        IF SELF:IsBuilderTrigger(table, DatabasePropertyType.DeleteTrigger, "delete")
            SELF:_restrictDelete := FindIncomingRestrictions(table, RiDelete)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD IsRiRestrict(relation AS DbcRelation, position AS INT) AS LOGIC
        VAR policy := relation:RIInfo
        RETURN policy != NULL .AND. policy:Length == 3 .AND. Char.ToUpperInvariant(policy[position]) == c'R'

    PRIVATE STATIC METHOD FindIncomingRestrictions(table AS DbcTable, position AS INT) AS KeyValuePair<DbcRelation,DbcTable>[]
        VAR rules := List<KeyValuePair<DbcRelation,DbcTable>>{}
        FOREACH VAR child IN table:Database:Tables
            FOREACH VAR relation IN child:Relations
                IF IsRiRestrict(relation, position) .AND. ;
                    String.Equals(relation:ParentTable, table:ObjectName, StringComparison.OrdinalIgnoreCase)
                    rules:Add(KeyValuePair<DbcRelation,DbcTable>{relation, child})
                ENDIF
            NEXT
        NEXT
        RETURN IIF(rules:Count == 0, NULL, rules:ToArray())

    OVERRIDE METHOD Delete() AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF SELF:_restrictDelete != NULL
            IF !SELF:_CheckReadOnlyWrite()
                RETURN FALSE
            ENDIF
            SELF:ForceRel()
            TRY
                IF SELF:_readRecord() .AND. SELF:_isValid .AND. !SELF:_Deleted
                    SELF:ValidateParentRestriction(SELF:_restrictDelete, FALSE)
                ENDIF
            CATCH ex AS Exception
                SELF:_dbfError(ex, Subcodes.ERDD_DATATYPE, Gencode.EG_DATATYPE, "DBFVFP.Delete", FALSE)
                RETURN FALSE
            END TRY
        ENDIF
        RETURN SUPER:Delete()

    PRIVATE METHOD ValidateParentRestriction(rules AS KeyValuePair<DbcRelation,DbcTable>[], editing AS LOGIC) AS VOID
        IF rules == NULL
            RETURN
        ENDIF
        FOREACH VAR rule IN rules
            VAR tag := SELF:RequireRiTag(rule:Key:ParentTag)
            VAR column := SELF:RequireRiColumn(tag)
            IF !tag:Candidate
                THROW Error{"Invalid referential integrity parent tag: " + tag:OrderName}
            ENDIF
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
            ENDIF
            VAR original := column:GetValue(SELF:_RecordBuffer)
            IF original == NULL .OR. original == DBNull.Value
                LOOP
            ENDIF
            IF editing .AND. Object.Equals(original, SELF:GetValue(column:Ordinal))
                LOOP
            ENDIF
            IF SELF:HasRiMatch(rule:Value, rule:Key:ChildTag, column, original, FALSE)
                SELF:RejectRiParent(editing)
            ENDIF
        NEXT
        RETURN

    PRIVATE METHOD IsBuilderTrigger(table AS DbcTable, propertyId AS DatabasePropertyType, operation AS STRING) AS LOGIC
        VAR trigger := table:Properties:GetValue<STRING>(propertyId)
        RETURN String.Equals(trigger?:Trim(), "__ri_" + operation + "_" + table:ObjectName:Replace(c' ', c'_') + "()", StringComparison.OrdinalIgnoreCase)

    PRIVATE METHOD ValidateRestrictInsert(editing AS LOGIC) AS VOID
        IF !IIF(editing, SELF:_riUpdateTrigger, SELF:_riInsertTrigger)
            RETURN
        ENDIF
        FOREACH VAR relation IN SELF:_restrictInsert
            VAR childTag := SELF:RequireRiTag(relation:ChildTag)
            VAR childColumn := SELF:RequireRiColumn(childTag)
            VAR value := SELF:GetValue(childColumn:Ordinal)
            IF editing
                IF SELF:_NullColumn != NULL
                    SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
                ENDIF
                VAR oldValue := childColumn:GetValue(SELF:_RecordBuffer)
                IF Object.Equals(value, oldValue)
                    LOOP
                ENDIF
            ENDIF
            IF value == NULL .OR. value == DBNull.Value .OR. !SELF:HasRiParent(relation, childColumn, value)
                SELF:RejectRiChild()
            ENDIF
        NEXT
        RETURN

    INTERNAL METHOD RequireRiTag(name AS STRING) AS CdxTag
        VAR tag := SELF:StructuralRiBag():Tags:FirstOrDefault({ item => String.Equals(item:OrderName, name, StringComparison.OrdinalIgnoreCase) })
        IF tag != NULL
            RETURN tag
        ENDIF
        THROW Error{"Missing structural tag for referential integrity: " + name}

    PRIVATE METHOD RequireRiColumn(tag AS CdxTag) AS DbfColumn
        VAR column := SELF:_GetColumn(SELF:FieldIndex(tag:Expression:Trim())) ASTYPE DbfColumn
        IF column == NULL .OR. (column:FieldType != DbFieldType.Integer .AND. column:FieldType != DbFieldType.Character)
            THROW Error{"Unsupported referential integrity key: " + tag:Expression}
        ENDIF
        RETURN column

    PRIVATE METHOD HasRiParent(relation AS DbcRelation, childColumn AS DbfColumn, value AS OBJECT) AS LOGIC
        VAR database := SELF:oDbcTable:Database
        VAR parent := database:FindTable(relation:ParentTable)
        RETURN SELF:HasRiMatch(parent, relation:ParentTag, childColumn, value, TRUE)

    PRIVATE METHOD HasRiMatch(table AS DbcTable, tagName AS STRING, sourceColumn AS DbfColumn, value AS OBJECT, requireCandidate AS LOGIC) AS LOGIC
        SELF:RequireRiTable(table)
        IF SELF:_riWriteScope != NULL
            RETURN SELF:_riWriteScope:Resolve(table):ProbeRiKey(tagName, sourceColumn:FieldType, value, requireCandidate, TRUE)
        ENDIF
        VAR areas := RuntimeState.DataSession
        VAR previous := areas:CurrentWorkareaNO
        VAR target := VfpRiScope.OpenTarget(VfpRiScope.TablePath(table), areas, OUT VAR opened)
        TRY
            IF !requireCandidate .AND. !target:GoCold()
                THROW Error{"Could not flush referential integrity table: " + target:FullPath}
            ENDIF
            RETURN target:ProbeRiKey(tagName, sourceColumn:FieldType, value, requireCandidate, FALSE)
        FINALLY
            TRY
                IF opened != 0
                    areas:CloseArea(opened)
                ENDIF
            FINALLY
                areas:CurrentWorkareaNO := previous
            END TRY
        END TRY

    PRIVATE METHOD RequireRiTable(table AS DbcTable) AS VOID
        IF table == NULL .OR. table:ObjectID == SELF:oDbcTable:ObjectID
            THROW Error{"Missing or self-referencing table in referential integrity rule for " + SELF:oDbcTable:ObjectName}
        ENDIF
        RETURN

    PRIVATE METHOD ProbeRiKey(tagName AS STRING, sourceType AS DbFieldType, value AS OBJECT, requireCandidate AS LOGIC, locked AS LOGIC) AS LOGIC
        VAR tag := SELF:RequireRiTag(tagName)
        VAR column := SELF:RequireRiColumn(tag)
        IF (requireCandidate .AND. !tag:Candidate) .OR. tag:IsConditional .OR. ;
            (!tag:Candidate .AND. tag:Unique) .OR. column:FieldType != sourceType
            THROW Error{"Incompatible referential integrity tag: " + tagName}
        ENDIF
        IF value IS STRING VAR text .AND. text:TrimEnd(c' '):Length > column:Length
            RETURN FALSE
        ENDIF
        IF locked
            RETURN tag:HasLiveRiKey(value, TRUE, requireCandidate)
        ENDIF
        USING VAR lease := SELF:PublicationGate:OpenRiAccess(RuntimeState.DataSession, SELF:FullPath, FALSE)
        RETURN tag:HasLiveRiKey(value, FALSE, requireCandidate)

    INTERNAL PROPERTY HasRiRules AS LOGIC GET SELF:_restrictInsert != NULL .OR. SELF:_restrictUpdate != NULL .OR. SELF:_restrictDelete != NULL

    INTERNAL PROPERTY RiRecordLength AS INT GET SELF:_RecordLength

    INTERNAL METHOD ReadRiRecord(record AS DWORD, buffer AS BYTE[]) AS VOID
        IF !SELF:_oStream:SafeReadAt(SELF:_getRecordPos(record), buffer, buffer:Length)
            THROW IOException{"Could not read the committed record for referential integrity: " + SELF:FullPath}
        ENDIF
        RETURN

    PRIVATE METHOD ReadRiValue(column AS DbfColumn, buffer AS BYTE[]) AS OBJECT
        IF SELF:_NullColumn != NULL
            SELF:_NullColumn:GetValue(buffer)
        ENDIF
        RETURN column:GetValue(buffer)

    PRIVATE STATIC METHOD IsRiLive(buffer AS BYTE[]) AS LOGIC
        RETURN buffer != NULL .AND. buffer[0] != (BYTE)c'*'

    INTERNAL METHOD IsPublishedRiRecord(record AS DWORD, parentKey AS LOGIC) AS LOGIC
        // A pending deletion in this workarea makes the parent unavailable immediately.
        IF parentKey .AND. SELF:_Hot .AND. SELF:_RecNo == record .AND. SELF:_Deleted
            RETURN FALSE
        ENDIF
        VAR txn := SELF:GetActiveTxnTable(FALSE)
        IF txn != NULL .AND. txn:TryGetRecord(record, OUT VAR staged)
            RETURN IsRiLive(staged)
        ENDIF
        VAR marker := BYTE[]{1}
        SELF:ReadRiRecord(record, marker)
        RETURN IsRiLive(marker)

    INTERNAL METHOD CollectRiChecks(before AS BYTE[], after AS BYTE[], checks AS List<VfpRiCheck>) AS VOID
        VAR wasLive := IsRiLive(before)
        VAR isLive := IsRiLive(after)
        TRY
            IF isLive .AND. IIF(wasLive, SELF:_riUpdateTrigger, SELF:_riInsertTrigger)
                FOREACH VAR relation IN SELF:_restrictInsert
                    VAR column := SELF:RequireRiColumn(SELF:RequireRiTag(relation:ChildTag))
                    VAR value := SELF:ReadRiValue(column, after)
                    IF !wasLive .OR. !Object.Equals(value, SELF:ReadRiValue(column, before))
                        VAR parent := SELF:oDbcTable:Database:FindTable(relation:ParentTable)
                        SELF:RequireRiTable(parent)
                        checks:Add(VfpRiCheck{parent, relation:ChildTag, relation:ParentTag, column:FieldType, value, TRUE, wasLive})
                    ENDIF
                NEXT
            ENDIF
            IF wasLive
                SELF:CollectParentRiChecks(SELF:_restrictUpdate, before, after, checks, TRUE)
                IF !isLive
                    SELF:CollectParentRiChecks(SELF:_restrictDelete, before, after, checks, FALSE)
                ENDIF
            ENDIF
        FINALLY
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
            ENDIF
        END TRY
        RETURN

    PRIVATE METHOD CollectParentRiChecks(rules AS KeyValuePair<DbcRelation,DbcTable>[], before AS BYTE[], after AS BYTE[], ;
            checks AS List<VfpRiCheck>, editing AS LOGIC) AS VOID
        IF rules == NULL .OR. (editing .AND. after == NULL)
            RETURN
        ENDIF
        FOREACH VAR rule IN rules
            VAR tag := SELF:RequireRiTag(rule:Key:ParentTag)
            VAR column := SELF:RequireRiColumn(tag)
            IF !tag:Candidate
                THROW Error{"Invalid referential integrity parent tag: " + tag:OrderName}
            ENDIF
            VAR original := SELF:ReadRiValue(column, before)
            IF original == NULL .OR. original == DBNull.Value
                LOOP
            ENDIF
            // A key changed before a deletion was removed by the update.
            VAR changed := after != NULL .AND. !Object.Equals(original, SELF:ReadRiValue(column, after))
            IF changed == editing
                SELF:RequireRiTable(rule:Value)
                checks:Add(VfpRiCheck{rule:Value, rule:Key:ParentTag, rule:Key:ChildTag, column:FieldType, original, FALSE, editing})
            ENDIF
        NEXT
        RETURN

    INTERNAL METHOD ValidateRiChecks(checks AS List<VfpRiCheck>, scope AS VfpRiScope, staged AS LOGIC) AS VOID
        VAR seen := IIF(staged, HashSet<ValueTuple<DbcTable, STRING, STRING, OBJECT, LOGIC>>{}, NULL)
        FOREACH VAR check IN checks
            IF seen != NULL .AND. !seen:Add(ValueTuple.Create(check:Table, check:SourceTag, check:TargetTag, check:Value, check:RequiresParent))
                LOOP
            ENDIF
            IF check:RequiresParent
                IF check:Value == NULL .OR. check:Value == DBNull.Value .OR. ;
                    !scope:Resolve(check:Table):ProbeRiKey(check:TargetTag, check:FieldType, check:Value, TRUE, TRUE)
                    SELF:RejectRiChild()
                ENDIF
            ELSEIF (!staged .OR. !SELF:ProbeRiKey(check:SourceTag, check:FieldType, check:Value, TRUE, TRUE)) .AND. ;
                    scope:Resolve(check:Table):ProbeRiKey(check:TargetTag, check:FieldType, check:Value, FALSE, TRUE)
                SELF:RejectRiParent(check:Editing)
            ENDIF
        NEXT
        RETURN

    PRIVATE METHOD RejectRiChild() AS VOID
        VAR failure := Error{"Insert restrict rule violated for " + SELF:oDbcTable:ObjectName + "."}
        failure:SubCode := 1539u
        THROW failure

    PRIVATE METHOD RejectRiParent(editing AS LOGIC) AS VOID
        THROW Error{IIF(editing, "Update", "Delete") + " restrict rule violated for " + SELF:oDbcTable:ObjectName + "."}

    INTERNAL METHOD IsPrimaryTag(tag AS STRING) AS LOGIC
        RETURN String.Equals(SELF:oDbcTable?:Properties:GetValue<STRING>(DatabasePropertyType.PrimaryKey), tag, StringComparison.OrdinalIgnoreCase)

    INTERNAL METHOD IsCatalogCandidateTag(tag AS STRING) AS LOGIC
        RETURN SELF:IsPrimaryTag(tag) .OR. (SELF:oDbcTable != NULL .AND. ;
            SELF:oDbcTable:Indexes:Any({entry => String.Equals(entry:ObjectName, tag, StringComparison.OrdinalIgnoreCase) .AND. ;
                entry:Properties:GetValue<LOGIC>(DatabasePropertyType.IsUnique)}))

    INTERNAL METHOD IsCursorCandidateTag(tag AS STRING) AS LOGIC
        RETURN SELF:OpenInfo:CursorCandidateTags != NULL .AND. SELF:OpenInfo:CursorCandidateTags:Contains(tag)

    OVERRIDE METHOD Pack() AS LOGIC
        IF VfpTransactionManager.CurrentLevel > 0 .AND. SELF:IsTransactable
            SELF:_dbfError(NULL, 1593u, Gencode.EG_UNSUPPORTED, "DBFVFP.Pack", FALSE)
            RETURN FALSE
        ENDIF
        RETURN SUPER:Pack()

    OVERRIDE METHOD Zap() AS LOGIC
        IF VfpTransactionManager.CurrentLevel > 0 .AND. SELF:IsTransactable
            SELF:_dbfError(NULL, 1593u, Gencode.EG_UNSUPPORTED, "DBFVFP.Zap", FALSE)
            RETURN FALSE
        ENDIF
        RETURN SUPER:Zap()

    OVERRIDE METHOD OrderCreate(info AS DbOrderCreateInfo) AS LOGIC
        IF VfpTransactionManager.CurrentLevel > 0 .AND. SELF:IsTransactable
            SELF:_dbfError(NULL, 1593u, Gencode.EG_UNSUPPORTED, "DBFVFP.OrderCreate", FALSE)
            RETURN FALSE
        ENDIF
        VAR created := SUPER:OrderCreate(info)
        IF created .AND. info:Candidate .AND. SELF:DeleteOnClose .AND. info:Order IS STRING VAR name
            IF SELF:OpenInfo:CursorCandidateTags == NULL
                SELF:OpenInfo:CursorCandidateTags := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
            ENDIF
            SELF:OpenInfo:CursorCandidateTags:Add(name)
        ENDIF
        RETURN created

    PRIVATE METHOD EnsureStructuralIndex() AS VOID
        IF !SELF:IsOpen .OR. SELF:oDbcTable == NULL .OR. ;
            (String.IsNullOrEmpty(SELF:oDbcTable:Properties:GetValue<STRING>(DatabasePropertyType.PrimaryKey)) .AND. ;
                !SELF:oDbcTable:Indexes:Any({entry => entry:Properties:GetValue<LOGIC>(DatabasePropertyType.IsUnique)})) .OR. ;
            SELF:_indexList:Bags:Any({bag => bag:Structural})
            RETURN
        ENDIF
        SELF:OpenStructuralIndex()
        RETURN

    PRIVATE METHOD OpenStructuralIndex() AS VOID
        LOCAL extension := CdxOrderBag.GetIndexExtFromDbfExt(SELF:FileName) AS STRING
        VAR path := Path.ChangeExtension(SELF:FileName, extension)
        VAR orderInfo := DbOrderInfo{}
        orderInfo:BagName := path
        IF !System.IO.File.Exists(path) .OR. !SELF:_indexList:Add(orderInfo, TRUE)
            THROW Error{"Could not load structural index " + path}
        ENDIF
        RETURN

    OVERRIDE METHOD OrderDestroy(orderInfo AS DbOrderInfo) AS LOGIC
        IF VfpTransactionManager.CurrentLevel > 0 .AND. SELF:IsTransactable
            SELF:_dbfError(NULL, 1593u, Gencode.EG_UNSUPPORTED, "DBFVFP.OrderDestroy", FALSE)
            RETURN FALSE
        ENDIF
        IF SELF:_indexList:FindOrder(orderInfo, OUT VAR tag) .AND. tag:Candidate
            THROW Error{"Cannot remove a key constraint with an index command"}
        ENDIF
        RETURN SUPER:OrderDestroy(orderInfo)

    PRIVATE METHOD CandidateBag() AS CdxOrderBag
        FOREACH VAR bag IN SELF:_indexList:Bags
            IF bag:Structural .AND. bag:Tags:Any({tag => tag:Candidate})
                RETURN bag
            ENDIF
        NEXT
        RETURN NULL

    PROTECTED OVERRIDE METHOD _BeginAppendIndexWrite() AS IDisposable
        SELF:EnsureStructuralIndex()
        IF SELF:HasRiRules .AND. !SELF:IsParticipatingInTransaction
            IF SELF:_ruleBuffer == NULL
                RETURN SELF:BeginRiWrite(NULL)
            ENDIF
            VAR checks := List<VfpRiCheck>{}
            SELF:CollectRiChecks(SELF:_RecordBuffer, SELF:_ruleBuffer, checks)
            IF checks:Count != 0
                RETURN SELF:BeginRiWrite(checks)
            ENDIF
        ENDIF
        VAR bag := SELF:CandidateBag()
        IF bag == NULL
            RETURN NULL
        ENDIF
        RETURN CandidateWriteLock{bag}

    PRIVATE METHOD StructuralRiBag() AS CdxOrderBag
        VAR bag := SELF:_indexList:Bags:FirstOrDefault({ item => item:Structural })
        IF bag == NULL
            VAR previous := SELF:_indexList:CurrentOrder
            TRY
                SELF:OpenStructuralIndex()
            FINALLY
                SELF:_indexList:CurrentOrder := previous
            END TRY
            bag := SELF:_indexList:Bags:First({ item => item:Structural })
        ENDIF
        RETURN bag

    PRIVATE METHOD BeginRiWrite(checks AS List<VfpRiCheck>) AS VfpRiScope
        VAR scope := VfpRiScope{Dictionary<STRING, IRdd>{StringComparer.OrdinalIgnoreCase}}
        TRY
            VAR writer := SELF:StructuralRiBag()
            VAR bags := SortedDictionary<STRING, CdxOrderBag>{StringComparer.OrdinalIgnoreCase}
            bags:Add(VfpTransactionSession.NormalizePath(writer:FullPath), writer)
            IF checks != NULL
                FOREACH VAR check IN checks
                    SELF:AddRiDependency(scope, bags, check:Table)
                NEXT
            ELSEIF SELF:_riInsertTrigger
                FOREACH VAR relation IN SELF:_restrictInsert
                    SELF:AddRiDependency(scope, bags, SELF:oDbcTable:Database:FindTable(relation:ParentTable))
                NEXT
            ENDIF
            FOREACH VAR bag IN bags:Values
                IF Object.ReferenceEquals(writer, bag)
                    scope:WriterLock := CandidateWriteLock{bag}
                ELSE
                    scope:AcquireDependency(bag)
                ENDIF
            NEXT
            scope:OrdinaryWriter := SELF
            SELF:_riWriteScope := scope
            RETURN scope
        CATCH ex AS TimeoutException
            scope:Dispose()
            THROW RddError{ex, Gencode.EG_LOCK_ERROR, Subcodes.ERDD_WRITE_LOCK}
        CATCH
            scope:Dispose()
            THROW
        END TRY

    PRIVATE METHOD AddRiDependency(scope AS VfpRiScope, bags AS SortedDictionary<STRING, CdxOrderBag>, table AS DbcTable) AS VOID
        SELF:RequireRiTable(table)
        VAR bag := scope:Resolve(table):StructuralRiBag()
        bags[VfpTransactionSession.NormalizePath(bag:FullPath)] := bag
        RETURN

    INTERNAL METHOD ClearRiWriteScope() AS VOID
        SELF:_riWriteScope := NULL
        RETURN

    PRIVATE METHOD ValidateCandidateKeys(recordNumber AS DWORD) AS VOID
        VAR bag := SELF:CandidateBag()
        IF bag != NULL
            VAR areas := RuntimeState.DataSession
            VAR previous := areas:CurrentWorkareaNO
            SELF:_validatingRule := TRUE
            TRY
                areas:CurrentWorkareaNO := SELF:Area
                FOREACH VAR tag IN bag:Tags
                    IF tag:Candidate
                        tag:ValidateCandidate(recordNumber)
                    ENDIF
                NEXT
            FINALLY
                SELF:_validatingRule := FALSE
                areas:CurrentWorkareaNO := previous
            END TRY
        ENDIF
        RETURN

    OVERRIDE METHOD OrderListRebuild() AS LOGIC
        IF !SELF:IsParticipatingInTransaction .OR. SELF:Shared .OR. SELF:ReadOnly
            RETURN SUPER:OrderListRebuild()
        ENDIF
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF !SELF:GoCold()
            RETURN FALSE
        ENDIF
        VAR replacements := Dictionary<CdxOrderBag, FileStream>{}
        VAR previous := SELF:_CaptureReplaySnapshot()
        TRY
            FOREACH VAR bag IN SELF:_indexList:Bags
                replacements:Add(bag, bag:BuildTransactionReplacement())
            NEXT
            VAR transaction := SELF:GetActiveTxnTable(TRUE)
            VAR level := VfpTransactionManager.CurrentLevel
            FOREACH VAR entry IN replacements
                transaction:StageRebuiltIndex(entry:Key, entry:Value, level)
            NEXT
            replacements:Clear()
            FOREACH VAR bag IN SELF:_indexList:Bags
                bag:RefreshFromCurrentStorage()
            NEXT
            RETURN TRUE
        CATCH ex AS Exception
            SELF:_dbfError(ex, Subcodes.EDB_CREATEINDEX, Gencode.EG_CORRUPTION, "REINDEX", FALSE)
            RETURN FALSE
        FINALLY
            FOREACH VAR stream IN replacements:Values
                stream:Dispose()
            NEXT
            SELF:_RestoreRecordBufferAfterReplay(previous)
        END TRY

    OVERRIDE METHOD Seek(seekInfo AS DbSeekInfo) AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        RETURN SUPER:Seek(seekInfo)

    OVERRIDE METHOD GoTop() AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        RETURN SUPER:GoTop()

    OVERRIDE METHOD GoBottom() AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        RETURN SUPER:GoBottom()

    OVERRIDE METHOD GoTo(recordNumber AS DWORD) AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        RETURN SUPER:GoTo(recordNumber)

    OVERRIDE METHOD SkipRaw(count AS LONG) AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        RETURN SUPER:SkipRaw(count)

    OVERRIDE METHOD OrderInfo(ordinal AS DWORD, info AS DbOrderInfo) AS OBJECT
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN NULL
        ENDIF
        USING VAR lease := operation
        IF !SELF:IsParticipatingInTransaction .OR. ;
            (ordinal != (DWORD)DbOrder_Info.DBOI_KEYADD .AND. ordinal != (DWORD)DbOrder_Info.DBOI_KEYDELETE)
            RETURN SUPER:OrderInfo(ordinal, info)
        ENDIF
        VAR transaction := SELF:GetActiveTxnTable(TRUE)
        VAR ownsScope := transaction:BeginOperation()
        LOCAL accepted := FALSE AS LOGIC
        TRY
            VAR result := SUPER:OrderInfo(ordinal, info)
            accepted := result IS LOGIC VAR ok .AND. ok
            RETURN result
        FINALLY
            IF ownsScope
                transaction:FinishOperation(accepted)
            ENDIF
        END TRY

    OVERRIDE METHOD GetValueFile(position AS LONG, fileName AS STRING) AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        RETURN SUPER:GetValueFile(position, fileName)

    OVERRIDE METHOD GoCold() AS LOGIC
        IF SELF:IsRiLookup
            RETURN TRUE
        ENDIF
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF SELF:_validatingRule
            THROW Error{"A CHECK rule cannot move or flush its own record"}
        ENDIF
        IF !SELF:_Hot
            RETURN SUPER:GoCold()
        ENDIF
        IF !SELF:IsParticipatingInTransaction
            IF SELF:_riWriteScope == NULL .AND. SELF:HasRiRules
                RETURN SELF:GoColdWithRi()
            ENDIF
            RETURN SUPER:GoCold()
        ENDIF
        VAR transaction := SELF:GetActiveTxnTable(TRUE)
        VAR ownsScope := transaction:BeginOperation()
        LOCAL accepted := FALSE AS LOGIC
        TRY
            accepted := SUPER:GoCold()
            RETURN accepted
        FINALLY
            IF ownsScope
                transaction:FinishOperation(accepted)
            ENDIF
        END TRY

    PRIVATE METHOD GoColdWithRi() AS LOGIC
        LOCAL scope := NULL AS VfpRiScope
        TRY
            IF !SELF:_NewRecord
                VAR before := BYTE[]{SELF:_RecordLength}
                SELF:ReadRiRecord(SELF:_RecNo, before)
                IF SELF:_NullColumn != NULL
                    SELF:_NullColumn:PutValue(0, SELF:_RecordBuffer)
                ENDIF
                VAR checks := List<VfpRiCheck>{}
                SELF:CollectRiChecks(before, SELF:_RecordBuffer, checks)
                IF checks:Count != 0
                    scope := SELF:BeginRiWrite(checks)
                    SELF:ValidateRiChecks(checks, scope, FALSE)
                ENDIF
            ENDIF
        CATCH ex AS Exception
            scope?:Dispose()
            SELF:_Hot := FALSE
            SELF:_BufferValid := FALSE
            SELF:_InvalidateInputBuffer()
            IF ex IS Error VAR error .AND. error:SubCode != 0
                SELF:_dbfError(ex, error:SubCode, Gencode.EG_DATATYPE, "DBFVFP.GoCold", FALSE)
            ELSE
                SELF:_dbfError(ex, Subcodes.ERDD_DATATYPE, Gencode.EG_DATATYPE, "DBFVFP.GoCold", FALSE)
            ENDIF
            RETURN FALSE
        END TRY
        USING VAR lease := scope
        RETURN SUPER:GoCold()

    OVERRIDE PROTECTED METHOD _writeRecord() AS LOGIC
        // Write VFP Null flags, if any
        IF SELF:_NullColumn != NULL .AND. ! SELF:_ReadOnly
            SELF:_NullColumn:PutValue(0, SELF:_RecordBuffer)
        ENDIF
        VAR txn := SELF:GetActiveTxnTable(TRUE)
        IF txn != NULL
            IF !SELF:_CheckReadOnlyWrite()
                RETURN FALSE
            ENDIF
            txn:StageRecord(SELF:_RecNo, SELF:_RecordBuffer, VfpTransactionManager.CurrentLevel)
            RETURN TRUE
        ENDIF
        RETURN SUPER:_writeRecord()
END CLASS

INTERNAL SEALED CLASS VfpReplayRecordSnapshot
    INTERNAL RecNo AS DWORD
    INTERNAL BufferValid AS LOGIC
    INTERNAL EoF AS LOGIC
    INTERNAL BoF AS LOGIC
    INTERNAL Deleted AS LOGIC
    INTERNAL RecordBuffer AS BYTE[]
END CLASS

INTERNAL SEALED CLASS CandidateWriteLock IMPLEMENTS IDisposable
    PRIVATE _bag AS CdxOrderBag
    INTERNAL CONSTRUCTOR(bag AS CdxOrderBag)
        IF !bag:XLock()
            THROW Error{"Could not lock structural index " + bag:FullPath}
        ENDIF
        SELF:_bag := bag
        RETURN
    PUBLIC METHOD Dispose() AS VOID
        SELF:_bag:UnLock()
        RETURN
END CLASS

END NAMESPACE

