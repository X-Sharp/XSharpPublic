//
// Copyright (c) B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING System.IO
USING System.Collections.Generic
USING System.Diagnostics
USING System.Linq
USING STATIC XSharp.Conversions

BEGIN NAMESPACE XSharp.RDD
/// <include file="XSharp.RDD.Docs.xml" path="doc/DBFVFP/*" />
[DebuggerDisplay("DBFVFP ({Alias,nq})")];
CLASS DBFVFP INHERIT DBFCDX IMPLEMENTS IVfpLinked
    PRIVATE CONST VFP_BACKLINKSIZE := 262 AS LONG
    PRIVATE oDbcTable       as DbcTable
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

    OVERRIDE METHOD Close() AS LOGIC
        LOCAL lOk AS LOGIC
        // This method deletes the temporary file after the file is closed
        LOCAL cFileName := SELF:_FileName AS STRING
        LOCAL cMemoName := "" AS STRING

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
        SELF:_defaultBlocks := NULL
        lOk := SUPER:Open(info)
        SELF:_lockScheme:Initialize( DbfLockingModel.FoxPro )
        XSharp.RuntimeState.AutoOpen := lOld
        IF lOk
            IF SELF:_Header:Version:IsVfp()
                SELF:_ReadDbcInfo()
            ENDIF
            IF XSharp.RuntimeState.AutoOpen
                SELF:OpenProductionIndex(info)
                IF RuntimeState.LastRddError != NULL
                    lOk := FALSE
                ENDIF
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

    OVERRIDE PROTECTED METHOD _readRecord() AS LOGIC
        LOCAL lOk AS LOGIC
        LOCAL lMustReadNull AS LOGIC
        lMustReadNull := ! SELF:_BufferValid
        lOk := SUPER:_readRecord()
        IF lOk .AND. SELF:_NullColumn != NULL .AND. lMustReadNull
            SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
        ENDIF
        RETURN lOk

    OVERRIDE METHOD AppendWithSuppliedFields(lReleaseLock AS LOGIC, supplied AS System.Predicate<INT>) AS LOGIC
        RETURN SELF:_AppendRecord(lReleaseLock, supplied)

    PROTECTED OVERRIDE METHOD _ApplyAppendDefaults(buffer AS BYTE[], supplied AS System.Predicate<INT>) AS BYTE[]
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
                    IF !(SELF:_Memo IS FPTMemo VAR memo) .OR. !memo:IsOpen
                        THROW Error{"Could not apply default to " + column:Name}
                    ENDIF
                    VAR bytes := IIF(column:IsBinary, (BYTE[])value, memo:EncodeValue(value))
                    // A staged row has no old block. Never reuse the current row's block.
                    VAR blockNumber := memo:_area:PutBlock(0, bytes)
                    IF blockNumber <= 0
                        THROW Error{"Could not apply default to " + column:Name}
                    ENDIF
                    IF memoBlocks == NULL
                        memoBlocks := List<INT>{}
                    ENDIF
                    memoBlocks:Add(blockNumber)
                    value := blockNumber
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

    OVERRIDE PROTECTED METHOD _writeRecord() AS LOGIC
        // Write VFP Null flags, if any
        IF SELF:_NullColumn != NULL .AND. ! SELF:_ReadOnly
            SELF:_NullColumn:PutValue(0, SELF:_RecordBuffer)
        ENDIF
        RETURN SUPER:_writeRecord()
END CLASS

END NAMESPACE

