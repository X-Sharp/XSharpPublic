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
PARTIAL CLASS DBFVFP INHERIT DBFCDX IMPLEMENTS IVfpSchemaIndex, IVfpOrderRead, IVfpHeaderLock, IVfpValidatedAppend, IVfpAutoIncrement, IDbCatalogLinkEdit, IDbWriteRules, IDbTransactableRdd
    PRIVATE CONST VFP_BACKLINKSIZE := 262 AS LONG
    PRIVATE oDbcTable       as DbcTable
    PRIVATE _hasWriteRules AS Nullable<LOGIC>
    PRIVATE _recordRuleProperties AS DatabasePropertyCollection
    PRIVATE _ruleBuffer AS BYTE[]
    PRIVATE _appendValueAt AS Func<INT,OBJECT>
    PRIVATE _appendDeleted AS LOGIC
    PRIVATE _appendCsv AS LOGIC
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

    PRIVATE _hasDefaults AS Nullable<LOGIC>
    PRIVATE _autoIncError AS LOGIC
    PROPERTY IVfpAutoIncrement.AutoIncError AS LOGIC GET SELF:_autoIncError SET SELF:_autoIncError := VALUE

    PROTECT _NullColumn     AS DbfNullColumn            // Column definition for _NullFlags, used in DBFVFP driver
    PROTECT _NullCount      AS LONG   // to count the NULL and Length bits for DBFVFP
    CONSTRUCTOR()
        SUPER()
        SELF:_AllowedFieldTypes := "BCDFGILMNPQTVWY0"
        RETURN
    OVERRIDE PROPERTY NullColumn as DbfNullColumn => SELF:_NullColumn
    OVERRIDE PROPERTY Driver         AS STRING GET nameof(DBFVFP)
    PROPERTY IVfpBufferedDml.OpenSequence AS INT64 GET IIF(SELF:IsAttachedReader .OR. SELF:IsRiLookup, 0, SELF:_openOrder)
    PUBLIC PROPERTY DbcName          AS STRING AUTO
    PUBLIC PROPERTY DbcPosition      AS INT GET DbfHeader.SIZE + SELF:_Fields:Length  * DbfField.SIZE +1
    PUBLIC PROPERTY CatalogName      AS STRING GET SELF:DbcName SET SELF:DbcName := VALUE
    INTERNAL PROPERTY DeleteOnClose  AS LOGIC AUTO
    PUBLIC NEW PROPERTY FullPath     AS STRING GET SUPER:FullPath
    PUBLIC PROPERTY IsDbcTable       AS LOGIC GET !String.IsNullOrEmpty(SELF:DbcName) .AND. !SELF:_Header:TableFlags:HasFlag(DBFTableFlags.IsDBC)
    OVERRIDE METHOD Create( openInfo AS DbOpenInfo ) AS LOGIC
        IF !SELF:TryEnterOperation(OUT VAR operationGuard)
            RETURN FALSE
        ENDIF
        USING VAR transactionAccess := operationGuard
        LOCAL isOk AS LOGIC
        IF openInfo:CreateCodePage > 0 .AND. ;
           (INT)CodePageExtensions.ToCodePage(CodePageExtensions.ToHeaderCodePage((OsCodepage)openInfo:CreateCodePage)) != openInfo:CreateCodePage
            SELF:_dbfError(Error{"Code page number is invalid"}, 1914u, Gencode.EG_ARG, "DBFVFP.Create", FALSE)
            RETURN FALSE
        ENDIF
        IF openInfo:CreateTemporary .AND. openInfo:Shared
            openInfo := openInfo:Clone()
            openInfo:Shared := FALSE
        ENDIF
        var aFieldCopy := SELF:_Fields // Save the fields, because the parent Create() will remove the flags
        isOk := SUPER:Create(openInfo)
        SELF:_OemConvert := FALSE
        IF isOk
            SELF:_Fields := aFieldCopy
            IF openInfo:CreateCodePage == 0
                SELF:_Header:CodePage := DbfHeaderCodepage.CP_DBF_DOS_OLD
            ELSEIF openInfo:CreateCodePage > 0
                SELF:_Header:CodePage := CodePageExtensions.ToHeaderCodePage((OsCodepage)openInfo:CreateCodePage)
                SELF:_determineCodePage()
            ENDIF
            SELF:_SetFoxHeader()
            SELF:InitializeVfpLocks()
        ENDIF
        // The provisional DBF header already assigned V/Q length bits. Rebuild
        // the entire bitmap from the final FoxPro field flags, just as on open.
        SELF:_NullCount := 0
        IF !isOk .OR. !SELF:_readFieldsHeader()
            RETURN FALSE
        ENDIF
        SELF:_autoIncError := RuntimeState.GetValue<LOGIC>(Set.AutoIncError)
        SELF:_ReadDbcInfo()
        IF openInfo:CreateTemporary
            SELF:DeleteOnClose := TRUE
            // Blob cursors require physical storage. Persist with CreateNew for both files.
            IF !SELF:Stream:IsPersistent .AND. SELF:_Fields:Any({ field => field:FieldType == DbFieldType.Blob })
                TRY
                    SELF:PersistCursorFiles()
                CATCH
                    SELF:Close()
                    THROW
                END TRY
            ENDIF
        ENDIF
        RETURN TRUE

    INTERNAL OVERRIDE METHOD _OpenStream(creating AS LOGIC) AS LOGIC
        IF !creating .OR. !SELF:OpenInfo:CreateTemporary .OR. SELF:Shared .OR. SELF:GetType() != typeof(DBFVFP)
            RETURN SUPER:_OpenStream(creating)
        ENDIF
        TRY
            // A temporary DBF can already be in use without a directory entry.
            SELF:_FileName := Path.GetFullPath(SELF:_FileName)
            IF SELF:HasOtherOpenAreaForSamePath() .OR. File.Exists(SELF:_FileName) .OR. Directory.Exists(SELF:_FileName)
                SELF:_dbfError(IOException{"Temporary file already exists: " + SELF:_FileName}, ERDD.CREATE_FILE, Gencode.EG_CREATE)
                RETURN FALSE
            ENDIF
            SELF:_oStream := XSharp.IO.DbStream{SELF:_FileName}
            SELF:_hFile := IntPtr.Zero
            RETURN TRUE
        CATCH failure AS Exception WHEN !(failure IS RddError)
            SELF:_dbfError(failure, ERDD.CREATE_FILE, Gencode.EG_CREATE)
            RETURN FALSE
        END TRY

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
        IF !SELF:_writeHeader() .OR. !SELF:_putEndOfFileMarker() .OR. !_oStream:SafeSetLength(SELF:_HeaderLength)
            SELF:_dbfError(Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "DBFVFP.Create")
        ENDIF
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

    PRIVATE _opening AS DbPublicationAccess
    INTERNAL ExclusiveRecoveryChecked AS LOGIC

    INTERNAL METHOD BeginOpenAccess() AS LOGIC
        IF VfpRiScope.CommitOpen != NULL .AND. Object.ReferenceEquals(VfpRiScope.CommitOpen, SELF:PublicationGate)
            SELF:_opening := SELF:PublicationGate:OpenAccess(RuntimeState.DataSession, SELF:FullPath, TRUE, SELF)
            RETURN TRUE
        ENDIF
        SELF:ExclusiveRecoveryChecked := FALSE
        VAR opened := SELF:TryOpenPublicationAccess(OUT SELF:_opening)
        SELF:ExclusiveRecoveryChecked := opened .AND. !SELF:Shared
        RETURN opened

    OVERRIDE METHOD Open(info AS DbOpenInfo) AS LOGIC
        IF !SELF:TryEnterOperation(OUT VAR operationGuard)
            RETURN FALSE
        ENDIF
        USING VAR transactionAccess := operationGuard
        TRY
            VAR opened := SELF:OpenVfp(info)
            IF !opened
                RETURN FALSE
            ENDIF
            // A transaction can reopen a parked owner in place of this instance.
            VAR applyDefaults := info:ApplyBufferingDefault .AND. SELF:GetType() == TYPEOF(DBFVFP)
            VAR owner := IIF(applyDefaults, (DBFVFP)RuntimeState.DataSession:GetRDD(info:Workarea), SELF)
            owner:_autoIncError := RuntimeState.GetValue<LOGIC>(Set.AutoIncError)
            IF applyDefaults .AND. RuntimeState.DataSession:TryGetCursorPropertyDefault(CursorProperty.Buffering, OUT VAR mode) .AND. ;
                    Convert.ToInt32(mode) > 1
                IF !RuntimeState.GetValue<LOGIC>(Set.MultiLocks)
                    owner:_dbfError(1589u, Gencode.EG_UNSUPPORTED, "USE", "Table or row buffering requires SET MULTILOCKS ON.", FALSE)
                    RETURN FALSE
                ENDIF
                owner:_edits := VfpEdits{}{Mode := Convert.ToInt32(mode)}
            ENDIF
            RETURN TRUE
        FINALLY
            SELF:_opening:Dispose()
            SELF:_opening := DbPublicationAccess{}
        END TRY

    PRIVATE METHOD OpenVfp(info AS DbOpenInfo) AS LOGIC
        LOCAL lOk AS LOGIC
        LOCAL lOld AS LOGIC
        IF info:CursorSource == NULL .AND. SELF:TryReopenTransactionTable(info, OUT VAR reopened)
            RETURN reopened
        ENDIF
        // Delay auto open until after we have read the DBC name and we have read the long fieldnames
        lOld := XSharp.RuntimeState.AutoOpen
        XSharp.RuntimeState.AutoOpen := FALSE
        SELF:DbcName := ""
        SELF:_NullCount := 0
        SELF:_hasDefaults := NULL
        SELF:RecordRuleProperties := NULL
        SELF:_ruleBlocks := NULL
        SELF:_predicates := NULL
        SELF:oDbcTable := NULL
        SELF:_restrictInsert := NULL
        SELF:_cascadeUpdate := FALSE
        SELF:_cascadeDelete := FALSE
        SELF:_riMappings := NULL
        SELF:_riUpdates := NULL
        SELF:_riDeletes := NULL
        SELF:_riInsertTrigger := VfpRiTrigger.Missing
        SELF:_riUpdateTrigger := VfpRiTrigger.Missing
        SELF:_riDeleteTrigger := VfpRiTrigger.Missing
        IF info:CursorSource IS DBFVFP VAR source
            // Resolve candidate and primary tags against the same catalog before loading the CDX.
            SELF:DbcName := source:DbcName
            SELF:oDbcTable := source:oDbcTable
            IF source:RecordRuleProperties != NULL
                SELF:RecordRuleProperties := DatabasePropertyCollection{}
                CopyProperties(source:RecordRuleProperties, SELF:RecordRuleProperties)
            ENDIF
            SELF:DeleteOnClose := source:DeleteOnClose
            info:CursorCandidateTags := source:OpenInfo:CursorCandidateTags
        ENDIF
        TRY
            lOk := SUPER:Open(info)
            IF lOk
                SELF:InitializeVfpLocks()
            ENDIF
        FINALLY
            XSharp.RuntimeState.AutoOpen := lOld
        END TRY
        IF lOk
            IF info:CursorSource != NULL
                RETURN TRUE
            ENDIF
            IF SELF:_Header:Version:IsVfp()
                SELF:_ReadDbcInfo()
            ENDIF
            info:RestoreCursorSchema?:Invoke(SELF)
            info:RestoreCursorSchema := NULL
            IF info:CursorCandidateTags != NULL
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

    PRIVATE METHOD ReadBacklinkBytes() AS BYTE[]
        VAR position := SELF:DbcPosition
        // A legacy DBF can start its first record immediately after the field terminator.
        IF !SELF:_Header:Version:IsVfp() .OR. position + VFP_BACKLINKSIZE > SELF:_HeaderLength .OR. ;
            SELF:_oStream:Length < SELF:_HeaderLength
            SELF:_dbfError(ERDD.CORRUPT_HEADER, Gencode.EG_CORRUPTION, "DBFVFP.ReadBacklink", "Missing Visual FoxPro database backlink space")
        ENDIF
        VAR buffer := BYTE[]{VFP_BACKLINKSIZE}
        IF !_oStream:SafeReadAt(position, buffer, buffer:Length)
            SELF:_dbfError(Subcodes.ERDD_READ, Gencode.EG_READ, "DBFVFP.ReadBacklink")
        ENDIF
        RETURN buffer

    PROTECTED METHOD _ReadDbcInfo() AS VOID
        VAR buffer := SELF:ReadBacklinkBytes()
        VAR count := System.Array.IndexOf<BYTE>(buffer, 0)
        IF count < 0
            SELF:_dbfError(ERDD.CORRUPT_HEADER, Gencode.EG_CORRUPTION, "DBFVFP.ReadBacklink")
        ENDIF
        SELF:DbcName := ""
        IF count > 0
            VAR enc := SELF:_Encoding ?? RuntimeState.WinEncoding
            VAR cName := enc:GetString(buffer, 0, count)
            SELF:DbcName := Path.Combine(Path.GetDirectoryName(SELF:_FileName), cName)
            SELF:_ReadDbcFieldNames()
        ENDIF
        RETURN

    PRIVATE METHOD StoreBacklink(source AS XSharp.IO.DbStream, buffer AS BYTE[], fullName AS STRING) AS VOID
        SELF:RejectStorageChange("DBFVFP.WriteBacklink", TRUE)
        TRY
            IF source != SELF:_oStream .OR. SELF:_ReadOnly .OR. !source:SafeWriteAt(SELF:DbcPosition, buffer, buffer:Length)
                SELF:_dbfError(Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "DBFVFP.WriteBacklink")
            ENDIF
            // A backlink alone does not set DBF's record-changed flag.
            source:Flush(RuntimeState.GetValue<LOGIC>(Set.HardCommit))
        CATCH failure AS IOException
            SELF:_dbfError(failure, Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "DBFVFP.WriteBacklink")
        END TRY
        SELF:DbcName := fullName
        RETURN

    PRIVATE METHOD PrepareLinkBytes(cPath AS STRING, restore OUT System.Action) AS System.Action
        SELF:RejectStorageChange("DBFVFP.WriteBacklink", TRUE)
        VAR source := SELF:_oStream
        VAR previous := SELF:ReadBacklinkBytes()
        VAR previousName := SELF:DbcName
        VAR buffer := BYTE[]{VFP_BACKLINKSIZE}
        VAR fullName := ""
        IF !String.IsNullOrEmpty(cPath)
            VAR enc := SELF:_Encoding ?? RuntimeState.WinEncoding
            VAR bytes := enc:GetBytes(cPath)
            IF bytes:Length >= buffer:Length .OR. cPath:Contains(e"\0") .OR. !String.Equals(enc:GetString(bytes), cPath, StringComparison.Ordinal)
                SELF:_dbfError(Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "DBFVFP.WriteBacklink", "Database path cannot be stored in the DBF header")
            ENDIF
            fullName := Path.GetFullPath(Path.Combine(Path.GetDirectoryName(SELF:_FileName), cPath))
            System.Array.Copy(bytes, buffer, bytes:Length)
        ENDIF
        restore := { => SELF:StoreBacklink(source, previous, previousName) }
        RETURN { => SELF:StoreBacklink(source, buffer, fullName) }

    /// <summary>Validate the new link before changing the catalog and retain the original bytes for recovery.</summary>
    PUBLIC METHOD PrepareBacklink(catalogPath AS STRING, restore OUT System.Action) AS System.Action
        VAR link := IIF(String.IsNullOrEmpty(catalogPath), "", DbcManager.MakeRelativePath(SELF:_FileName, catalogPath))
        RETURN SELF:PrepareLinkBytes(link, OUT restore)

    /// <summary>Write a database path or clear the backlink for a free table.</summary>
    PUBLIC METHOD WriteBacklink(cPath AS STRING) AS VOID
        VAR apply := SELF:PrepareLinkBytes(cPath, OUT NULL)
        apply()
        RETURN

    /// <summary>Computes and writes a relative backlink path to <paramref name="cCatalogPath"/>.</summary>
    PUBLIC METHOD WriteRelativeBacklink(cCatalogPath AS STRING) AS VOID
        IF String.IsNullOrEmpty(cCatalogPath)
            SELF:ClearBacklink()
            RETURN
        ENDIF
        SELF:WriteBacklink(DbcManager.MakeRelativePath(SELF:_FileName, cCatalogPath))
        RETURN

    /// <summary>Clears the 262-byte backlink slot so the table becomes free.</summary>
    PUBLIC METHOD ClearBacklink() AS VOID
        SELF:WriteBacklink("")
        RETURN

    /// <summary>
    /// Returns a relative path from <paramref name="cFromFile"/> to <paramref name="cToFile"/>
    /// when both files share the same directory; otherwise returns the absolute path of
    /// <paramref name="cToFile"/>.
    /// </summary>
    PUBLIC STATIC METHOD MakeRelativePath(cFromFile AS STRING, cToFile AS STRING) AS STRING
        RETURN DbcManager.MakeRelativePath(cFromFile, cToFile)

    PROTECTED METHOD _ReadDbcFieldNames() AS VOID
        LOCAL previousError := RuntimeState.LastRddError AS Exception
        LOCAL cDbcFile AS STRING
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
            // An implicit FoxPro open must allow structural tag changes without selecting the DBC.
            VAR active := DbcManager.ActiveDatabase
            TRY
                IF RuntimeState.Dialect != XSharpDialect.FoxPro .OR. !Dbc.Open(cDbcFile, TRUE, FALSE, FALSE)
                    Dbc.Open(cDbcFile, TRUE, TRUE, FALSE)
                ENDIF
            FINALLY
                IF RuntimeState.Dialect == XSharpDialect.FoxPro
                    DbcManager.Activate(active)
                ENDIF
            END TRY
            oDb := Dbc.FindDatabase(cDbcFile)
        ENDIF
        IF oDb != NULL
            VAR baseName := System.IO.Path.GetFileNameWithoutExtension(SELF:FileName)
            VAR oTable := oDb:FindTable(baseName)
            // Logical names and DBF basenames can refer to different tables in the same DBC.
            IF RuntimeState.Dialect == XSharpDialect.FoxPro .AND. oTable != NULL .AND. ;
                !String.Equals(DbcManager.ResolveTablePath(oDb, oTable, baseName), SELF:FullPath, StringComparison.OrdinalIgnoreCase)
                oTable := DbTableFileSwap.FindRegistrationByPath(oDb, SELF:FullPath) ?? oTable
                oTable:GetData()
            ENDIF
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
                            VAR aliasKey := oColumn:Alias:ToUpper()
                            IF !SELF:_fieldNames:ContainsKey(aliasKey)
                                SELF:_fieldNames:Add(aliasKey, nPos-1)
                            ENDIF
                        ENDIF
                    NEXT
                ENDIF
            ENDIF
        ENDIF
        // Restore any pre-existing error without letting best-effort DBC lookup
        // errors bleed into the subsequent OpenProductionIndex error check.
        RuntimeState.LastRddError := previousError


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

    INTERNAL METHOD IsTemporaryIndex(fileName AS STRING) AS LOGIC
        RETURN SELF:DeleteOnClose .AND. SELF:Exclusive .AND. SELF:GetType() == typeof(DBFVFP) .AND. ;
            !SELF:IsTransactable .AND. SELF:IsStructuralIndex(fileName)

    OVERRIDE METHOD Info(nOrdinal AS INT, oNewValue AS OBJECT) AS OBJECT
        LOCAL oResult AS OBJECT
        oResult := NULL
        BEGIN SWITCH nOrdinal
        CASE DbInfo.DBI_ROLLBACK
            oResult := SUPER:Info(nOrdinal, oNewValue)
            IF !SELF:DrainRetiredMemos()
                oResult := FALSE
            ENDIF
        CASE DbInfo.DBI_CANPUTREC WHEN SELF:_edits != NULL
            oResult := FALSE
        CASE DbInfo.DBI_CODEPAGE WHEN SELF:_Header:CodePage == DbfHeaderCodepage.CP_DBF_DOS_OLD
            oResult := 0
        CASE DbInfo.DBI_ISTEMPORARY
            oResult := SELF:DeleteOnClose
            IF oNewValue IS LOGIC VAR lValue .AND. lValue != SELF:DeleteOnClose .AND. ;
                !SELF:RejectStorageChange("DBI_ISTEMPORARY")
                IF SELF:DeleteOnClose .AND. !lValue .AND. SELF:IsOpen
                    SELF:PersistCursorFiles()
                ENDIF
                SELF:DeleteOnClose := lValue
            ENDIF
        OTHERWISE
            oResult := SUPER:Info(nOrdinal, oNewValue)
        END SWITCH
        RETURN oResult

    OVERRIDE PROTECTED METHOD _readRecord() AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        LOCAL lOk AS LOGIC
        LOCAL lMustReadNull AS LOGIC
        lMustReadNull := ! SELF:_BufferValid
        IF lMustReadNull .AND. !SELF:EoF .AND. SELF:RecNo <= SELF:NavigationCount
            IF SELF:_edits != NULL .AND. SELF:ReadBufferRow(OUT VAR pending)
                SELF:LoadRecordImage(pending:Image)
                RETURN TRUE
            ENDIF
            VAR txn := SELF:GetActiveTxnTable(FALSE)
            IF txn != NULL .AND. (SELF:_storageContext == NULL .OR. !SELF:HasPendingWriterRecord()) .AND. ;
                    txn:TryGetRecord(SELF:_RecNo, OUT VAR staged)
                SELF:LoadRecordImage(staged)
                RETURN TRUE
            ENDIF
        ENDIF
        lOk := SUPER:_readRecord()
        IF !lOk .AND. DbStatementReads.RequiresReadErrors(RuntimeState.DataSession)
            SELF:_dbfError(Subcodes.ERDD_READ, Gencode.EG_READ, "DBFVFP.ReadRecord")
        ENDIF
        IF lOk .AND. SELF:_NullColumn != NULL .AND. (lMustReadNull .OR. !SELF:_BufferValid)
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
        IF SELF:IsAttachedReader
            RETURN SELF:_CheckReadOnlyWrite()
        ENDIF
        IF SELF:_ruleBuffer != NULL .OR. SELF:_validatingRule
            THROW Error{"Recursive append in a CHECK rule"}
        ENDIF
        RETURN SELF:AppendWithTransactionCheckpoint(lReleaseLock, supplied)

    PRIVATE PROPERTY HasMemoKey AS LOGIC GET SELF:_HasMemo .AND. ;
        SELF:_indexList:Bags:Any({ bag => bag:Tags:Any({ tag => tag:MemoKey .AND. !tag:Custom }) })

    PRIVATE METHOD ValidateMemoKeys() AS VOID
        IF SELF:HasMemoKey
            FOREACH VAR bag IN SELF:_indexList:Bags
                FOREACH VAR tag IN bag:Tags
                    IF tag:MemoKey .AND. !tag:Custom
                        tag:ValidateMemoWidth()
                    ENDIF
                NEXT
            NEXT
        ENDIF
        RETURN

    PROTECTED OVERRIDE METHOD _ApplyAppendDefaults(buffer AS BYTE[], supplied AS System.Predicate<INT>) AS BYTE[]
        IF SELF:_submittingAppend != NULL .OR. SELF:_appendValueAt != NULL .OR. SELF:_appendValues != NULL .OR. SELF:HasWriteRules .OR. SELF:HasMemoKey
            RETURN SELF:PrepareCheckedAppend(buffer, supplied)
        ENDIF
        IF !SELF:_hasDefaults:HasValue
            SELF:_hasDefaults := SELF:_Fields:Any({ field => field != NULL .AND. !String.IsNullOrEmpty(field:DefaultValue) })
        ENDIF
        RETURN IIF(SELF:_hasDefaults:Value, SELF:PrepareCheckedAppend(buffer, supplied), buffer)

    PUBLIC PROPERTY HasWriteRules AS LOGIC
        GET
            SELF:EnsureStructuralIndex()
            IF !SELF:_hasWriteRules:HasValue
                SELF:_hasWriteRules := !String.IsNullOrWhiteSpace(SELF:RecordRuleProperties?:GetValue<STRING>(DatabasePropertyType.RuleExpression)) .OR. ;
                    (SELF:_Fields != NULL .AND. SELF:_Fields:Any({ field => field != NULL .AND. !String.IsNullOrWhiteSpace(field:RuleExpression) }))
            ENDIF
            RETURN SELF:_hasWriteRules:Value .OR. SELF:_restrictInsert != NULL .OR. SELF:_riUpdates != NULL .OR. SELF:CandidateBag() != NULL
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
        IF SELF:IsAttachedReader
            RETURN SELF:_CheckReadOnlyWrite()
        ENDIF
        IF SELF:_ruleBuffer != NULL .OR. SELF:_validatingRule
            THROW Error{"Recursive append in a CHECK rule"}
        ENDIF
        RETURN SELF:AppendWithTransactionCheckpoint(lReleaseLock, NULL)

    // VALUES, MEMVAR, NAME and SELECT reject supplied keys before reserving counters.
    METHOD IVfpAutoIncrement.CheckAutoIncrement(supplied AS Predicate<INT>) AS LOGIC
        IF SELF:_autoIncError .AND. RuntimeState.Dialect == XSharpDialect.FoxPro
            VAR field := SELF:_SuppliedAutoIncrement(supplied)
            RETURN field == NULL .OR. SELF:AllowGeneratedField(field)
        ENDIF
        RETURN TRUE

    PRIVATE METHOD AllowGeneratedField(field AS DbfColumn) AS LOGIC
        IF SELF:_autoIncError
            VAR name := field:ColumnName:ToUpperInvariant()
            SELF:_dbfError(2088u, Gencode.EG_READONLY, "FIELDPUT", "Field " + name + " is read-only", FALSE)
            RuntimeState.LastRddError:Data["DBFVFP.ReadOnlyField"] := name
            RETURN FALSE
        ENDIF
        RETURN TRUE

    PUBLIC METHOD AppendValidatedValues(supplied AS Predicate<INT>, valueAt AS Func<INT,OBJECT>) AS LOGIC
        RETURN SELF:AppendValidatedValues(supplied, valueAt, FALSE, FALSE)

    PRIVATE METHOD AppendValidatedValues(supplied AS Predicate<INT>, valueAt AS Func<INT,OBJECT>, deleted AS LOGIC, csv AS LOGIC) AS LOGIC
        SELF:CheckAppendRecursion()
        SELF:_appendDeleted := deleted
        SELF:_appendCsv := csv
        SELF:_appendValueAt := valueAt
        TRY
            RETURN SELF:AppendWithSuppliedFields(FALSE, supplied)
        FINALLY
            SELF:_appendValueAt := NULL
            SELF:_appendDeleted := FALSE
            SELF:_appendCsv := FALSE
        END TRY

    PRIVATE METHOD CheckAppendRecursion() AS VOID
        IF SELF:_ruleBuffer != NULL .OR. SELF:_appendValues != NULL .OR. SELF:_appendValueAt != NULL
            THROW Error{"Recursive append in a CHECK rule"}
        ENDIF
        RETURN

    PUBLIC METHOD AppendValues(assignments AS System.Action) AS LOGIC
        IF !SELF:_CheckReadOnlyWrite() .OR. !SELF:TryEnterOperation(OUT VAR operationGuard)
            RETURN FALSE
        ENDIF
        USING VAR transactionAccess := operationGuard
        SELF:CheckAppendRecursion()
        SELF:_appendValues := Dictionary<INT,OBJECT>{}
        TRY
            assignments()
            RETURN SELF:AppendWithTransactionCheckpoint(FALSE, NULL)
        FINALLY
            SELF:_appendValues := NULL
        END TRY

    // Evaluate in declaration order against the new image, including earlier supplied values.
    PRIVATE METHOD AppendValue(column AS DbfColumn, index AS INT, supplied AS Predicate<INT>, value OUT OBJECT) AS LOGIC
        value := NULL
        IF supplied != NULL .AND. supplied:Invoke(index)
            IF SELF:_appendValueAt == NULL
                RETURN FALSE
            ENDIF
            value := SELF:_appendValueAt:Invoke(index)
        ELSEIF SELF:_appendValues != NULL .AND. SELF:_appendValues:TryGetValue(index, OUT value)
            RETURN TRUE
        ELSEIF !SELF:_appendCsv .AND. !(column IS DbfAutoIncrementColumn) .AND. !String.IsNullOrWhiteSpace(column:DefaultValue)
            value := SELF:EvalRuleExpression(column:DefaultValue)
        ELSE
            RETURN FALSE
        ENDIF
        RETURN TRUE

    PRIVATE METHOD PrepareCheckedAppend(buffer AS BYTE[], supplied AS Predicate<INT>) AS BYTE[]
        SELF:_ruleBuffer := (BYTE[])buffer:Clone()
        IF SELF:_appendDeleted
            SELF:_ruleBuffer[0] := (BYTE)c'*'
        ENDIF
        // Earlier field rules can read a memo before its block has been allocated.
        SELF:_imageMemos := SELF:_submittingAppend?:Memos
        TRY
            FOR LOCAL index := 1 AS INT TO SELF:FieldCount
                VAR column := (DbfColumn)SELF:_Fields[index - 1]
                IF SELF:_submittingAppend != NULL
                    IF column:IsMemo
                        SELF:StageRuleValue(column, SELF:_submittingAppend:Memos[index])
                    ENDIF
                    // Buffered fields were checked on assignment or when leaving the row.
                    LOOP
                ELSEIF column IS DbfAutoIncrementColumn .AND. RuntimeState.Dialect == XSharpDialect.FoxPro
                    IF SELF:_appendValueAt != NULL .AND. supplied(index) .AND. !SELF:AllowGeneratedField(column)
                        THROW RuntimeState.LastRddError
                    ENDIF
                ELSEIF SELF:AppendValue(column, index, supplied, OUT VAR value)
                    IF RuntimeState.Dialect == XSharpDialect.FoxPro .AND. !SELF:ValidAssignment(column, value)
                        THROW RuntimeState.LastRddError
                    ENDIF
                    SELF:StageRuleValue(column, value)
                ENDIF
                IF !SELF:_appendDeleted
                    SELF:CheckRule(column:RuleExpression, column:RuleText, column:ColumnName, 1582u)
                ENDIF
            NEXT
            SELF:CheckRecordRule()
            // Append writes the DBF before GoCold. Reject overflows while the row is still staged.
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(SELF:_ruleBuffer)
            ENDIF
            SELF:ValidateMemoKeys()
            SELF:ValidateCandidateKeys(0)
            SELF:ValidateRestrictInsert(FALSE)
            IF SELF:_submittingAppend != NULL .AND. SELF:_newMemoBlocks != NULL .AND. SELF:IsParticipatingInTransaction
                DbCommitJournal.Probe("stage.memo", SELF:FullPath)
            ENDIF
            SELF:TrackMemoChanges(SELF:_newMemoBlocks)
            RETURN SELF:_ruleBuffer
        CATCH
            SELF:ReleaseRuleMemoBlocks(FALSE)
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
            ENDIF
            THROW
        FINALLY
            SELF:_ruleBuffer := NULL
            SELF:_imageMemos := NULL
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
        IF DbRuleEvaluation.CompilePredicate == NULL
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
                predicate := DbRuleEvaluation.CompilePredicate:Invoke(expression)
                SELF:_predicates:Add(expression, predicate)
            ENDIF
            RETURN predicate:Invoke()
        FINALLY
            SELF:_validatingRule := FALSE
            areas:CurrentWorkareaNO := previous
        END TRY

    PRIVATE METHOD CheckRecordRule() AS VOID
        VAR properties := SELF:RecordRuleProperties
        IF properties != NULL .AND. !(SELF:_ruleBuffer != NULL .AND. SELF:_ruleBuffer[0] == (BYTE)c'*')
            SELF:CheckRule(properties:GetValue<STRING>(DatabasePropertyType.RuleExpression), ;
                properties:GetValue<STRING>(DatabasePropertyType.RuleText), SELF:Alias, 1583u)
        ENDIF
        RETURN

    OVERRIDE METHOD GetValue(nFldPos AS LONG) AS OBJECT
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN NULL
        ENDIF
        USING VAR lease := operation
        IF SELF:_edits != NULL .AND. SELF:MustForceRel
            SELF:ResolveBufferRelation()
        ENDIF
        IF SELF:_imageMemos != NULL .AND. SELF:_imageMemos:TryGetValue(nFldPos, OUT VAR savedMemo)
            RETURN savedMemo
        ENDIF
        IF SELF:_ruleBuffer == NULL .AND. SELF:_edits != NULL .AND. SELF:ReadBufferRow(OUT VAR row) .AND. ;
                row:Memos != NULL .AND. row:Memos:TryGetValue(nFldPos, OUT VAR memoValue)
            RETURN memoValue
        ENDIF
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
            IF SELF:_Memo IS FPTMemo VAR memo
                RETURN memo:DecodeField(column, memo:Area:GetBlock(block), SELF:ReturnRawData)
            ENDIF
            RETURN column:BlankValue()
        ENDIF
        RETURN value

    PRIVATE METHOD StageRuleValue(column AS DbfColumn, value AS OBJECT, fromFile := FALSE AS LOGIC) AS VOID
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
            IF fromFile .OR. (value != NULL .AND. value != DBNull.Value)
                value := SELF:AllocateStagedMemo(column, value, REF SELF:_newMemoBlocks, fromFile)
            ELSEIF !column:IsNullable
                value := 0
            ENDIF
        ENDIF
        IF !column:PutValue(value, SELF:_ruleBuffer)
            THROW Error{"Could not write " + column:Name}
        ENDIF
        IF SELF:_NullColumn != NULL
            SELF:_NullColumn:PutValue(0, SELF:_ruleBuffer)
        ENDIF
        RETURN

    PRIVATE METHOD AllocateStagedMemo(column AS DbfColumn, value AS OBJECT, blocks REF List<INT>, ;
            fromFile := FALSE AS LOGIC) AS INT
        VAR block := SELF:WriteMemoBlock(column, value, fromFile)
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
            IF committed
                IF SELF:_memoPublicationHandled
                    SELF:TrackMemoChanges(SELF:_newMemoBlocks)
                ELSEIF !SELF:TrackMemoChanges(SELF:_newMemoBlocks, SELF:_oldMemoBlocks) .AND. SELF:_oldMemoBlocks != NULL
                    FOREACH VAR block IN SELF:_oldMemoBlocks
                        memo:DeleteBlock(block)
                    NEXT
                ENDIF
            ELSEIF SELF:_newMemoBlocks != NULL
                FOREACH VAR block IN SELF:_newMemoBlocks
                    memo:DeleteBlock(block)
                NEXT
            ENDIF
        ENDIF
        RETURN

    PRIVATE METHOD ValidAssignment(column AS DbfColumn, value AS OBJECT) AS LOGIC
        IF value == NULL .OR. value == DBNull.Value
            IF !column:IsNullable
                SELF:_dbfError(1581u, Gencode.EG_DATATYPE, "FIELDPUT", "Field does not accept null values.", FALSE)
                RETURN FALSE
            ENDIF
        ELSEIF !(value IS STRING) .AND. ((column:FieldType == DbFieldType.Memo .AND. !(value IS BYTE[])) .OR. ;
                (column:FieldType == DbFieldType.Character .AND. !(value IS CHAR)))
            SELF:_dbfError(9u, Gencode.EG_DATATYPE, "FIELDPUT", "Data type mismatch.", FALSE)
            RETURN FALSE
        ENDIF
        RETURN TRUE

    OVERRIDE METHOD PutValue(nFldPos AS LONG, value AS OBJECT) AS LOGIC
        IF SELF:_edits != NULL .AND. SELF:_appendValues == NULL .AND. SELF:_ruleBuffer == NULL
            RETURN SELF:BufferChange(nFldPos, value)
        ENDIF
        IF RuntimeState.Dialect == XSharpDialect.FoxPro .AND. SELF:_GetColumn(nFldPos) IS DbfColumn VAR field
            IF field IS DbfAutoIncrementColumn
                RETURN SELF:AllowGeneratedField(field)
            ENDIF
            IF !SELF:ValidAssignment(field, value)
                RETURN FALSE
            ENDIF
        ENDIF
        // EditCore takes its own publication lease. Release it before an implicit
        // cascade transaction reserves this table for publication.
        IF SELF:_cascadeUpdate .AND. SELF:_cascade == NULL .AND. SELF:_ruleBuffer == NULL .AND. ;
                SELF:_appendValues == NULL .AND. !SELF:_validatingRule .AND. !SELF:EoF
            RETURN SELF:EditRecord({ => SELF:PutValue(nFldPos, value) })
        ENDIF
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
            RETURN SUPER:PutValue(nFldPos, value)
        ENDIF
        RETURN SELF:PutRuleValue(nFldPos, value)

    PRIVATE METHOD PutRuleValue(nFldPos AS LONG, value AS OBJECT, fromFile := FALSE AS LOGIC) AS LOGIC
        VAR column := SELF:_GetColumn(nFldPos) ASTYPE DbfColumn
        IF column == NULL
            RETURN FALSE
        ENDIF
        VAR previous := SELF:GetValue(nFldPos)
        SELF:StageRuleValue(column, value, fromFile)
        IF SELF:_ruleBuffer[0] != (BYTE)c'*' .AND. !Object.Equals(previous, SELF:GetValue(nFldPos))
            SELF:CheckRule(column:RuleExpression, column:RuleText, column:ColumnName, 1582u)
        ENDIF
        RETURN TRUE

    PUBLIC METHOD EditRecord(assignments AS System.Action) AS LOGIC
        RETURN SELF:EditRecord(assignments, OUT NULL)

    PRIVATE METHOD EditRecord(assignments AS System.Action, accepted OUT LOGIC) AS LOGIC
        accepted := FALSE
        IF !SELF:_CheckReadOnlyWrite()
            RETURN FALSE
        ENDIF
        IF SELF:_edits != NULL
            RETURN SELF:BufferAssignments(assignments)
        ENDIF
        IF SELF:_cascade == NULL .AND. SELF:_cascadeUpdate
            RETURN SELF:RunCascade({ => SELF:EditCore(assignments) }, OUT accepted)
        ENDIF
        TRY
            RETURN SELF:EditCore(assignments, OUT accepted)
        CATCH ex AS Exception
            SELF:_ReportVfpWriteError(ex, "DBFVFP.EditRecord")
            RETURN FALSE
        END TRY

    PRIVATE METHOD EditCore(assignments AS System.Action) AS LOGIC
        RETURN SELF:EditCore(assignments, OUT NULL)

    PRIVATE METHOD EditCore(assignments AS System.Action, accepted OUT LOGIC) AS LOGIC
        accepted := FALSE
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
        LOCAL publishing := FALSE AS LOGIC
        LOCAL saved := NULL AS VfpReplayRecordSnapshot
        LOCAL indexWrite := NULL AS IDisposable
        TRY
            assignments()
            IF Enumerable.SequenceEqual<BYTE>(SELF:_RecordBuffer, SELF:_ruleBuffer)
                RETURN TRUE
            ENDIF
            SELF:CheckRecordRule()
            indexWrite := SELF:_BeginAppendIndexWrite()
            SELF:ValidateCandidateKeys(SELF:RecNo)
            VAR deleting := SELF:_ruleBuffer[0] == (BYTE)c'*' .AND. SELF:_RecordBuffer[0] != (BYTE)c'*'
            IF SELF:_cascade != NULL
                SELF:_cascade:Collect(SELF, SELF:_RecordBuffer, IIF(deleting, NULL, SELF:_ruleBuffer))
            ELSEIF deleting
                SELF:ValidateParentRestriction(SELF:_riDeletes, FALSE)
            ELSE
                SELF:ValidateRestrictInsert(TRUE)
                SELF:ValidateParentRestriction(SELF:_riUpdates, TRUE)
            ENDIF
            VAR candidate := SELF:_ruleBuffer
            SELF:_ruleBuffer := NULL
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
            ENDIF
            saved := SELF:_CaptureReplaySnapshot()
            SELF:_recordWritten := FALSE
            IF !SELF:GoHot()
                RETURN FALSE
            ENDIF
            publishing := TRUE
            Array.Copy(candidate, SELF:_RecordBuffer, candidate:Length)
            SELF:_Deleted := candidate[0] == (BYTE)c'*'
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(candidate)
            ENDIF
            RETURN SELF:PublishCheckedEdit(OUT accepted)
        CATCH ex AS Exception
            SELF:_ReportVfpWriteError(ex, "DBFVFP.EditRecord")
            RETURN FALSE
        FINALLY
            SELF:_ruleBuffer := NULL
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
            ENDIF
            TRY
                IF !accepted .AND. publishing
                    SELF:_Hot := FALSE
                    SELF:_RestoreRecordBufferAfterReplay(saved)
                    publishing := FALSE
                ENDIF
                IF accepted .OR. !publishing
                    SELF:ReleaseRuleMemoBlocks(accepted)
                ENDIF
            FINALLY
                SELF:_newMemoBlocks := NULL
                SELF:_oldMemoBlocks := NULL
                indexWrite?:Dispose()
            END TRY
        END TRY

    // Keep record acceptance separate from later header, memo or unlock errors.
    PRIVATE METHOD PublishCheckedEdit(accepted OUT LOGIC) AS LOGIC
        accepted := FALSE
        SELF:_recordWritten := FALSE
        TRY
            VAR ok := SELF:GoCold()
            accepted := ok
            RETURN ok
        FINALLY
            IF !SELF:IsParticipatingInTransaction .AND. SELF:_recordWritten
                accepted := TRUE
                IF SELF:_Hot
                    SELF:_Hot := FALSE
                    SELF:_bufferHeaderPending := TRUE
                ENDIF
            ENDIF
        END TRY

    INTERNAL METHOD _ReportVfpWriteError(ex AS Exception, methodName AS STRING) AS VOID
        LOCAL subCode := Subcodes.ERDD_DATATYPE AS DWORD
        LOCAL gencode := Gencode.EG_DATATYPE AS Gencode
        IF ex IS Error VAR err
            IF err:SubCode != 0
                subCode := err:SubCode
            ENDIF
            IF err:Gencode != 0
                gencode := (Gencode)err:Gencode
            ELSEIF err:Message != NULL .AND. err:Message:IndexOf("busy", StringComparison.OrdinalIgnoreCase) >= 0
                gencode := Gencode.EG_LOCK
            ENDIF
        ELSEIF ex IS IOException
            gencode := Gencode.EG_WRITE
            subCode := Subcodes.ERDD_WRITE
        ENDIF
        SELF:_dbfError(ex, subCode, gencode, methodName, FALSE)
        IF subCode == 1884u .AND. ex:Data["DBFVFP.CandidateTag"] IS STRING VAR tag
            RuntimeState.LastRddError:Data["DBFVFP.CandidateTag"] := tag
        ENDIF
        RETURN

    PROTECTED OVERRIDE METHOD IsPrimaryOrderTag(tagName AS STRING) AS LOGIC
        RETURN SELF:IsPrimaryTag(tagName)

    INTERNAL OVERRIDE METHOD TreatsCustomTagFlagAsCandidate(tagName AS STRING, structural AS LOGIC) AS LOGIC
        IF !structural
            RETURN FALSE
        ENDIF
        IF SELF:OpenInfo != NULL .AND. SELF:OpenInfo:CursorCandidateTags != NULL
            RETURN SELF:OpenInfo:CursorCandidateTags:Contains(tagName)
        ENDIF
        IF SELF:oDbcTable != NULL
            RETURN SELF:IsCatalogCandidateTag(tagName)
        ENDIF
        RETURN TRUE

    INTERNAL OVERRIDE METHOD SupportsOrderCollation() AS LOGIC
        RETURN TRUE

    INTERNAL OVERRIDE METHOD PadsZeroLengthIndexKeys() AS LOGIC
        RETURN TRUE

    INTERNAL OVERRIDE METHOD IsPublishedOrderRecord(record AS DWORD, parentKey AS LOGIC) AS LOGIC
        RETURN SELF:IsPublishedRiRecord(record, parentKey)

    INTERNAL METHOD IsPrimaryTag(tag AS STRING) AS LOGIC
        RETURN String.Equals(SELF:oDbcTable?:Properties:GetValue<STRING>(DatabasePropertyType.PrimaryKey), tag, StringComparison.OrdinalIgnoreCase)

    INTERNAL METHOD IsCatalogCandidateTag(tag AS STRING) AS LOGIC
        RETURN SELF:IsPrimaryTag(tag) .OR. (SELF:oDbcTable != NULL .AND. ;
            SELF:oDbcTable:Indexes:Any({entry => String.Equals(entry:ObjectName, tag, StringComparison.OrdinalIgnoreCase) .AND. ;
                entry:Properties:GetValue<LOGIC>(DatabasePropertyType.IsUnique)}))

    PRIVATE METHOD PrepareMaintenance(operation AS STRING, reindex := FALSE AS LOGIC) AS LOGIC
        IF SELF:BufferMode >= 4
            IF reindex
                IF !SELF:TryValidatePendingRow()
                    RETURN FALSE
                ENDIF
                IF SELF:_edits:Rows:Count == 0
                    RETURN TRUE
                ENDIF
            ENDIF
            SELF:_dbfError(1579u, Gencode.EG_UNSUPPORTED, operation, FALSE)
            RETURN FALSE
        ENDIF
        RETURN SELF:LeaveBufferRow()

    OVERRIDE METHOD Pack() AS LOGIC
        IF SELF:RejectTransactionCommand("DBFVFP.Pack")
            RETURN FALSE
        ENDIF
        IF SELF:DeleteOnClose .AND. SELF:BufferMode < 4 .AND. RuntimeState.Dialect == XSharpDialect.FoxPro
            SELF:_dbfError(1115u, Gencode.EG_UNSUPPORTED, "DBFVFP.Pack", FALSE)
            RETURN FALSE
        ENDIF
        IF !SELF:PrepareMaintenance("DBFVFP.Pack")
            RETURN FALSE
        ENDIF
        RETURN SUPER:Pack()

    OVERRIDE METHOD Zap() AS LOGIC
        IF SELF:RejectTransactionCommand("DBFVFP.Zap") .OR. !SELF:PrepareMaintenance("DBFVFP.Zap")
            RETURN FALSE
        ENDIF
        RETURN SUPER:Zap()

    OVERRIDE METHOD OrderCreate(info AS DbOrderCreateInfo) AS LOGIC
        // INDEX ON passes CANDIDATE via OrdCondSet. Consume it even if this command fails.
        IF SELF:OrderCondInfo:IsCandidate .AND. RuntimeState.Dialect == XSharpDialect.FoxPro
            SELF:OrderCondInfo:IsCandidate := FALSE
            info:Candidate := TRUE
        ENDIF
        IF SELF:RejectTransactionCommand("DBFVFP.OrderCreate") .OR. !SELF:PrepareMaintenance("DBFVFP.OrderCreate")
            RETURN FALSE
        ENDIF
        IF !info:CatalogManaged .AND. SELF:IsDatabaseIndex(info:BagName)
            IF !(info:Order IS STRING VAR tag) .OR. String.IsNullOrWhiteSpace(tag)
                info:Order := CdxOrderBag.DefaultTagName(SELF:FullPath)
            ENDIF
            RETURN SELF:ChangeDatabaseIndex((STRING)info:Order, info)
        ENDIF
        VAR created := SUPER:OrderCreate(info)
        IF created .AND. !SELF:_Header:Version:IsVfp()
            SELF:InitializeVfpLocks()
        ENDIF
        IF created .AND. info:Candidate .AND. SELF:DeleteOnClose .AND. info:Order IS STRING VAR name
            IF SELF:OpenInfo:CursorCandidateTags == NULL
                SELF:OpenInfo:CursorCandidateTags := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
            ENDIF
            SELF:OpenInfo:CursorCandidateTags:Add(name)
        ENDIF
        RETURN created

    PRIVATE METHOD EnsureStructuralIndex() AS VOID
        IF !SELF:IsOpen .OR. SELF:oDbcTable == NULL .OR. SELF:_indexList:Bags:Any({bag => bag:Structural}) .OR. ;
            (String.IsNullOrEmpty(SELF:oDbcTable:Properties:GetValue<STRING>(DatabasePropertyType.PrimaryKey)) .AND. ;
                !SELF:oDbcTable:Indexes:Any({entry => entry:Properties:GetValue<LOGIC>(DatabasePropertyType.IsUnique)}))
            RETURN
        ENDIF
        // Opening each tag evaluates its expression on record one. Keep the caller's row.
        VAR state := SELF:_GetState()
        TRY
            SELF:OpenStructuralIndex()
        FINALLY
            SELF:_SetState(state)
        END TRY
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

    METHOD DropStagedKey(orderInfo AS DbOrderInfo) AS LOGIC
        IF SELF:Shared .OR. SELF:IsDbcTable .OR. SELF:RejectTransactionCommand("DBFVFP.DropStagedKey")
            RETURN FALSE
        ENDIF
        RETURN SELF:DestroyOrder(orderInfo)

    OVERRIDE METHOD OrderDestroy(orderInfo AS DbOrderInfo) AS LOGIC
        IF SELF:RejectTransactionCommand("DBFVFP.OrderDestroy")
            RETURN FALSE
        ENDIF
        LOCAL destroyed AS LOGIC
        IF SELF:_indexList:FindOrder(orderInfo, OUT VAR tag) .AND. tag != NULL .AND. SELF:IsDatabaseIndex(tag:OrderBag:FullPath)
            destroyed := SELF:ChangeDatabaseIndex(tag:OrderName, NULL)
        ELSE
            IF tag != NULL .AND. SELF:_storageContext == NULL .AND. tag:Candidate
                THROW Error{"Cannot remove a key constraint with an index command"}
            ENDIF
            destroyed := SELF:DestroyOrder(orderInfo)
        ENDIF
        IF destroyed .AND. SELF:_edits != NULL
            SELF:_edits:Tag := NULL
            SELF:_edits:Keys := NULL
            SELF:_edits:Position := NULL
            IF tag != NULL .AND. tag:Unique
                FOREACH VAR row IN SELF:_edits:Rows:Values
                    row:UniqueKeys?:Remove(tag)
                NEXT
            ENDIF
        ENDIF
        RETURN destroyed

    PRIVATE METHOD DestroyOrder(orderInfo AS DbOrderInfo) AS LOGIC
        VAR destroyed := SUPER:OrderDestroy(orderInfo)
        IF destroyed .AND. (SELF:DeleteOnClose .OR. !SELF:_Header:Version:IsVfp())
            SELF:MarkDbfHeader(SELF:_FileName, FALSE)
            IF !SELF:_Header:Version:IsVfp()
                SELF:InitializeVfpLocks()
            ENDIF
        ENDIF
        RETURN destroyed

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

    PRIVATE METHOD ValidateCandidateKeys(recordNumber AS DWORD, pending := NULL AS Predicate<DWORD>) AS VOID
        VAR bag := SELF:CandidateBag()
        IF bag != NULL
            VAR areas := RuntimeState.DataSession
            VAR previous := areas:CurrentWorkareaNO
            SELF:_validatingRule := TRUE
            TRY
                areas:CurrentWorkareaNO := SELF:Area
                FOREACH VAR tag IN bag:Tags
                    IF tag:Candidate
                        VAR key := tag:ValidateCandidate(recordNumber, pending)
                        IF key != NULL .AND. pending != NULL .AND. SELF:_edits:Rows:Count > 1
                            SELF:ValidatePendingCandidates(tag, key)
                        ENDIF
                    ENDIF
                NEXT
            FINALLY
                SELF:_validatingRule := FALSE
                areas:CurrentWorkareaNO := previous
            END TRY
        ENDIF
        RETURN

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
            RETURN SELF:DrainRetiredMemos() .AND. SUPER:GoCold()
        ENDIF
        TRY
            SELF:ValidateMemoKeys()
        CATCH failure AS RddError WHEN failure:SubCode == 2199u
            SELF:DiscardPendingTransactionRecord()
            SELF:_InvalidateInputBuffer()
            RuntimeState.LastRddError := failure
            RETURN FALSE
        END TRY
        IF !SELF:IsParticipatingInTransaction
            TRY
                IF SELF:_riWriteScope == NULL .AND. SELF:HasRiRules
                    RETURN SELF:GoColdWithRi()
                ENDIF
                RETURN SELF:GoColdPublication()
            CATCH failure AS RddError WHEN failure:SubCode == 2199u
                // The old record and its memo are still live. Do not retry this edit on unlock.
                SELF:DiscardPendingTransactionRecord()
                SELF:_InvalidateInputBuffer()
                RuntimeState.LastRddError := failure
                RETURN FALSE
            END TRY
        ENDIF
        VAR transaction := SELF:GetActiveTxnTable(TRUE)
        VAR ownsScope := transaction:BeginOperation()
        LOCAL accepted := FALSE AS LOGIC
        TRY
            accepted := SELF:GoColdPublication()
            RETURN accepted
        FINALLY
            IF ownsScope
                IF !accepted
                    // A subsequent unlock or reposition must not retry a rejected write.
                    SELF:DiscardPendingTransactionRecord()
                    SELF:_InvalidateInputBuffer()
                ENDIF
                transaction:FinishOperation(accepted)
                IF accepted .AND. SELF:HasOtherAreas
                    SELF:PublishRecordChange()
                ENDIF
            ENDIF
        END TRY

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
            txn:StageRecord(SELF:_RecNo, SELF:_RecordBuffer, DbTransactionManager.CurrentLevel)
            DbCommitJournal.Probe("stage.record", SELF:FullPath)
            RETURN TRUE
        ENDIF
        RETURN SUPER:_writeRecord()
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
