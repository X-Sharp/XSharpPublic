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
CLASS DBFVFP INHERIT DBFCDX IMPLEMENTS IVfpLinked, IVfpWriteRules
    PRIVATE CONST VFP_BACKLINKSIZE := 262 AS LONG
    PRIVATE oDbcTable       as DbcTable
    PRIVATE _hasWriteRules AS Nullable<LOGIC>
    PRIVATE _restrictInsert AS DbcRelation[]
    PRIVATE _restrictUpdate AS KeyValuePair<DbcRelation,DbcTable>[]
    PRIVATE _restrictDelete AS KeyValuePair<DbcRelation,DbcTable>[]
    PRIVATE _cascadeUpdate AS KeyValuePair<DbcRelation,DbcTable>[]
    PRIVATE _cascadeDelete AS KeyValuePair<DbcRelation,DbcTable>[]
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

    OVERRIDE METHOD Close() AS LOGIC
        LOCAL lOk AS LOGIC
        // This method deletes the temporary file after the file is closed
        LOCAL cFileName := SELF:_FileName AS STRING
        LOCAL cMemoName := "" AS STRING

        TRY
            DbcSessionTransactionManager.AreaClosing(SELF)
        CATCH ex AS Exception
            SELF:_dbfError(ex, Subcodes.ERDD_CLOSE_FILE, Gencode.EG_CLOSE, "DBFVFP.Close", FALSE)
            RETURN FALSE
        END TRY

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
        FileMutationRegistry.BeforeSetLength(_oStream, SELF:_HeaderLength)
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
        SELF:_cascadeUpdate := NULL
        SELF:_cascadeDelete := NULL
        SELF:_riInsertTrigger := FALSE
        SELF:_riUpdateTrigger := FALSE
        SELF:_defaultBlocks := NULL
        TRY
            VAR transactionCoordinator := DbcWriteTransaction{}
            transactionCoordinator:RecoverForOpen(info:FullName)
        CATCH ex AS Exception
            SELF:_dbfError(ex, Subcodes.ERDD_CORRUPT, Gencode.EG_CORRUPTION, "DBFVFP.Open", FALSE)
            XSharp.RuntimeState.AutoOpen := lOld
            RETURN FALSE
        END TRY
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
            SELF:GoTop()
            TRY
                DbcSessionTransactionManager.AreaOpened(SELF)
            CATCH ex AS Exception
                SELF:_dbfError(ex, Subcodes.ERDD_OPEN_FILE, Gencode.EG_OPEN, "DBFVFP.Open", FALSE)
                lOk := FALSE
            END TRY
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
        FileMutationRegistry.BeforeWrite(_oStream, nPos, buffer:Length)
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
        IF SELF:_ruleBuffer != NULL .OR. SELF:_validatingRule
            THROW Error{"Recursive append in a CHECK rule"}
        ENDIF
        RETURN SELF:_AppendRecord(lReleaseLock, supplied)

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
        IF SELF:_ruleBuffer != NULL .OR. SELF:_validatingRule
            THROW Error{"Recursive append in a CHECK rule"}
        ENDIF
        RETURN SUPER:Append(lReleaseLock)

    PUBLIC METHOD AppendValues(assignments AS System.Action) AS LOGIC
        IF SELF:_ruleBuffer != NULL .OR. SELF:_appendValues != NULL
            THROW Error{"Recursive append in a CHECK rule"}
        ENDIF
        SELF:_appendValues := Dictionary<INT,OBJECT>{}
        TRY
            assignments()
            RETURN SELF:_AppendRecord(TRUE, NULL)
        FINALLY
            SELF:_appendValues := NULL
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
                FOREACH VAR block IN SELF:_oldMemoBlocks
                    memo:DeleteBlock(block)
                NEXT
            ELSEIF !committed .AND. SELF:_newMemoBlocks != NULL
                FOREACH VAR block IN SELF:_newMemoBlocks
                    memo:DeleteBlock(block)
                NEXT
            ENDIF
        ENDIF
        RETURN

    OVERRIDE METHOD PutValue(nFldPos AS LONG, value AS OBJECT) AS LOGIC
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

    PUBLIC METHOD EditRecord(assignments AS System.Action) AS LOGIC
        RETURN SELF:EditRecordInternal(assignments, NULL, NULL)

    PRIVATE METHOD EditRecordInternal(assignments AS System.Action, context AS DbcRiWriteContext, ;
        transaction AS DbcWriteTransactionScope) AS LOGIC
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
        LOCAL ownsContext := FALSE AS LOGIC
        LOCAL ownsTransaction := FALSE AS LOGIC
        LOCAL operationContext := context AS DbcRiWriteContext
        LOCAL writeTransaction := transaction AS DbcWriteTransactionScope
        LOCAL errorToRestore := NULL AS Exception
        LOCAL indexWrite := NULL AS IDisposable
        VAR cascadeChanges := List<DbcRiUpdateChange>{}
        VAR hasSelfCascade := SELF:_cascadeUpdate != NULL .AND. ;
            SELF:_cascadeUpdate:Any({ rule => rule:Value:ObjectID == SELF:oDbcTable:ObjectID })
        TRY
            VAR stagesMemoValues := SELF:_cascadeUpdate != NULL .AND. ;
                SELF:_Fields:Any({ field => field IS DbfColumn VAR column .AND. column:IsMemo })
            IF writeTransaction == NULL .AND. stagesMemoValues
                VAR workareas := RuntimeState.DataSession
                operationContext := DbcRiWriteContext{SELF, workareas:CurrentWorkareaNO}
                ownsContext := TRUE
                SELF:PrepareUpdateCascadeAreas(operationContext, SELF:GetCascadeTags(), HashSet<STRING>{StringComparer.OrdinalIgnoreCase})
                writeTransaction := DbcSessionTransactionManager.BeginNestedOperation(SELF, operationContext:GetParticipants())
                IF writeTransaction == NULL
                    writeTransaction := DbcWriteTransaction{}:Begin(SELF:oDbcTable:Database:FileName, operationContext:GetParticipants())
                ENDIF
                ownsTransaction := TRUE
            ENDIF
            assignments()
            IF Enumerable.SequenceEqual<BYTE>(SELF:_RecordBuffer, SELF:_ruleBuffer)
                RETURN TRUE
            ENDIF
            SELF:CheckRecordRule()
            indexWrite := SELF:_BeginAppendIndexWrite()
            SELF:ValidateCandidateKeys(SELF:RecNo)
            SELF:ValidateRestrictInsert(TRUE)
            SELF:ValidateParentRestriction(SELF:_restrictUpdate, TRUE)
            VAR cascadeTags := SELF:GetChangedCascadeTags()
            IF cascadeTags:Count != 0
                IF writeTransaction == NULL
                    VAR workareas := RuntimeState.DataSession
                    operationContext := DbcRiWriteContext{SELF, workareas:CurrentWorkareaNO}
                    ownsContext := TRUE
                    SELF:PrepareUpdateCascadeAreas(operationContext, cascadeTags, HashSet<STRING>{StringComparer.OrdinalIgnoreCase})
                    writeTransaction := DbcSessionTransactionManager.BeginNestedOperation(SELF, operationContext:GetParticipants())
                    IF writeTransaction == NULL
                        writeTransaction := DbcWriteTransaction{}:Begin(SELF:oDbcTable:Database:FileName, operationContext:GetParticipants())
                    ENDIF
                    ownsTransaction := TRUE
                ENDIF
                FOREACH VAR tag IN cascadeTags
                    VAR oldValue := SELF:GetRiKeyValue(tag, SELF:_RecordBuffer)
                    VAR newValue := SELF:GetRiKeyValue(tag, SELF:_ruleBuffer)
                    IF operationContext:MarkCascadeUpdate(SELF, SELF:RecNo, tag, newValue)
                        FOREACH VAR column IN SELF:GetChangedCascadeSourceColumns(tag)
                            operationContext:MarkUpdate(SELF, SELF:RecNo, column:Ordinal, column:GetValue(SELF:_ruleBuffer))
                        NEXT
                        IF hasSelfCascade
                            cascadeChanges:Add(DbcRiUpdateChange{tag, oldValue, newValue})
                        ENDIF
                        SELF:UpdateCascadeChildren(tag, oldValue, newValue, operationContext, writeTransaction, FALSE)
                    ENDIF
                NEXT
            ENDIF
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
            IF committed .AND. hasSelfCascade .AND. cascadeChanges:Count > 0
                indexWrite?:Dispose()
                indexWrite := NULL
                FOREACH VAR change IN cascadeChanges
                    SELF:UpdateCascadeChildren(change:Tag, change:OldValue, change:NewValue, ;
                        operationContext, writeTransaction, TRUE)
                NEXT
            ENDIF
            IF committed .AND. ownsTransaction
                writeTransaction:Commit()
            ENDIF
            RETURN committed
        CATCH ex AS Exception
            LOCAL failure := ex AS Exception
            IF ownsTransaction .AND. writeTransaction != NULL
                TRY
                    writeTransaction:Rollback()
                    committed := FALSE
                CATCH rollbackError AS Exception
                    failure := rollbackError
                END TRY
            ENDIF
            IF failure IS Error VAR error .AND. error:SubCode != 0
                SELF:_dbfError(failure, error:SubCode, Gencode.EG_DATATYPE, "DBFVFP.EditRecord", FALSE)
            ELSE
                SELF:_dbfError(failure, Subcodes.ERDD_DATATYPE, Gencode.EG_DATATYPE, "DBFVFP.EditRecord", FALSE)
            ENDIF
            errorToRestore := RuntimeState.LastRddError
            RETURN FALSE
        FINALLY
            TRY
                indexWrite?:Dispose()
            FINALLY
                SELF:_ruleBuffer := NULL
                IF SELF:_NullColumn != NULL
                    SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
                ENDIF
                IF committed .OR. !publishing
                    SELF:ReleaseRuleMemoBlocks(committed)
                ENDIF
                SELF:_newMemoBlocks := NULL
                SELF:_oldMemoBlocks := NULL
                IF ownsTransaction .OR. ownsContext
                    TRY
                        IF ownsTransaction
                            writeTransaction?:Dispose()
                            DbcSessionTransactionManager.RefreshAreaStreams()
                        ENDIF
                    FINALLY
                        TRY
                            IF ownsContext
                                operationContext?:RestoreAndClose()
                            ENDIF
                        FINALLY
                            IF errorToRestore != NULL
                                RuntimeState.LastRddError := errorToRestore
                            ENDIF
                        END TRY
                    END TRY
                ENDIF
            END TRY
        END TRY

    PRIVATE METHOD LoadRiRules(table AS DbcTable) AS VOID
        VAR updateTrigger := SELF:IsBuilderTrigger(table, DatabasePropertyType.UpdateTrigger, "update")
        SELF:_riUpdateTrigger := updateTrigger
        IF table:Relations:Any({ relation => IsRiRestrict(relation, RiInsert) })
            SELF:_riInsertTrigger := SELF:IsBuilderTrigger(table, DatabasePropertyType.InsertTrigger, "insert")
            IF SELF:_riInsertTrigger .OR. SELF:_riUpdateTrigger
                SELF:_restrictInsert := table:Relations:Where({ relation => IsRiRestrict(relation, RiInsert) }):ToArray()
            ENDIF
        ENDIF
        IF updateTrigger
            SELF:_restrictUpdate := FindIncomingRestrictions(table, RiUpdate)
            SELF:_cascadeUpdate := FindIncomingRules(table, RiUpdate, c'C')
        ENDIF
        IF SELF:IsBuilderTrigger(table, DatabasePropertyType.DeleteTrigger, "delete")
            SELF:_restrictDelete := FindIncomingRestrictions(table, RiDelete)
            SELF:_cascadeDelete := FindIncomingRules(table, RiDelete, c'C')
        ENDIF
        RETURN

    PRIVATE METHOD GetChangedCascadeTags() AS List<CdxTag>
        VAR changed := List<CdxTag>{}
        IF SELF:_cascadeUpdate == NULL .OR. SELF:_ruleBuffer == NULL
            RETURN changed
        ENDIF
        FOREACH VAR tag IN SELF:GetCascadeTags()
            VAR oldValue := SELF:GetRiKeyValue(tag, SELF:_RecordBuffer)
            VAR newValue := SELF:GetRiKeyValue(tag, SELF:_ruleBuffer)
            IF !tag:RiKeysEqual(oldValue, newValue)
                changed:Add(tag)
            ENDIF
        NEXT
        RETURN changed

    PRIVATE METHOD GetCascadeTags() AS List<CdxTag>
        VAR tags := List<CdxTag>{}
        IF SELF:_cascadeUpdate == NULL
            RETURN tags
        ENDIF
        VAR seen := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        FOREACH VAR rule IN SELF:_cascadeUpdate
            VAR tag := SELF:RequireRiTag(rule:Key:ParentTag)
            IF !tag:Candidate .OR. tag:IsConditional
                THROW Error{"Invalid referential integrity parent tag: " + tag:OrderName}
            ENDIF
            IF seen:Add(tag:OrderName)
                tags:Add(tag)
            ENDIF
        NEXT
        RETURN tags

    PRIVATE METHOD GetCascadeTagsForField(fieldNumber AS INT) AS List<CdxTag>
        VAR tags := List<CdxTag>{}
        FOREACH VAR tag IN SELF:GetCascadeTags()
            IF tag:UsesField(fieldNumber)
                tags:Add(tag)
            ENDIF
        NEXT
        RETURN tags

    PRIVATE METHOD GetChangedCascadeSourceColumns(tag AS CdxTag) AS List<DbfColumn>
        VAR columns := List<DbfColumn>{}
        IF SELF:_ruleBuffer == NULL
            RETURN columns
        ENDIF
        FOREACH VAR field IN SELF:_Fields
            IF field IS DbfColumn VAR column .AND. tag:UsesField(column:Ordinal) .AND. ;
                !Object.Equals(SELF:GetRiColumnValue(column, SELF:_RecordBuffer), ;
                    SELF:GetRiColumnValue(column, SELF:_ruleBuffer))
                columns:Add(column)
            ENDIF
        NEXT
        RETURN columns

    PRIVATE STATIC METHOD IsRiRestrict(relation AS DbcRelation, position AS INT) AS LOGIC
        RETURN IsRiPolicy(relation, position, c'R')

    PRIVATE STATIC METHOD IsRiPolicy(relation AS DbcRelation, position AS INT, policyValue AS CHAR) AS LOGIC
        VAR policy := relation:RIInfo
        RETURN policy != NULL .AND. policy:Length == 3 .AND. Char.ToUpperInvariant(policy[position]) == Char.ToUpperInvariant(policyValue)

    PRIVATE STATIC METHOD FindIncomingRestrictions(table AS DbcTable, position AS INT) AS KeyValuePair<DbcRelation,DbcTable>[]
        RETURN FindIncomingRules(table, position, c'R')

    PRIVATE STATIC METHOD FindIncomingRules(table AS DbcTable, position AS INT, policy AS CHAR) AS KeyValuePair<DbcRelation,DbcTable>[]
        VAR rules := List<KeyValuePair<DbcRelation,DbcTable>>{}
        FOREACH VAR child IN table:Database:Tables
            FOREACH VAR relation IN child:Relations
                IF IsRiPolicy(relation, position, policy) .AND. ;
                    String.Equals(relation:ParentTable, table:ObjectName, StringComparison.OrdinalIgnoreCase)
                    rules:Add(KeyValuePair<DbcRelation,DbcTable>{relation, child})
                ENDIF
            NEXT
        NEXT
        RETURN IIF(rules:Count == 0, NULL, rules:ToArray())

    OVERRIDE METHOD Delete() AS LOGIC
        IF SELF:_cascadeDelete != NULL
            VAR succeeded := SELF:DeleteWithCascade()
            IF !succeeded .AND. RuntimeState.LastRddError == NULL
                SELF:_dbfError(NULL, Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "DBFVFP.Delete", ;
                    "Cascade delete failed for " + SELF:FileName, XSharp.Severity.ES_ERROR, FALSE)
            ENDIF
            RETURN succeeded
        ENDIF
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

    PRIVATE METHOD DeleteWithCascade() AS LOGIC
        VAR workareas := RuntimeState.DataSession
        VAR context := DbcRiWriteContext{SELF, workareas:CurrentWorkareaNO}
        LOCAL transaction := NULL AS DbcWriteTransactionScope
        LOCAL errorToRestore := NULL AS Exception
        TRY
            IF !SELF:_CheckReadOnlyWrite()
                THROW Error{"Cascade delete is not allowed on the read-only parent table: " + SELF:FileName}
            ENDIF
            SELF:ForceRel()
            IF !SELF:_readRecord() .OR. !SELF:_isValid .OR. SELF:_Deleted
                IF !SUPER:Delete()
                    THROW Error{"Could not delete parent record from " + SELF:FileName}
                ENDIF
                RETURN TRUE
            ENDIF
            SELF:PrepareCascadeAreas(context, HashSet<STRING>{StringComparer.OrdinalIgnoreCase})
            transaction := DbcSessionTransactionManager.BeginNestedOperation(SELF, context:GetParticipants())
            IF transaction == NULL
                transaction := DbcWriteTransaction{}:Begin(SELF:oDbcTable:Database:FileName, context:GetParticipants())
            ENDIF
            VAR succeeded := SELF:DeleteRiRow(context)
            IF succeeded
                transaction:Commit()
            ELSE
                transaction:Rollback()
                THROW Error{"Cascade delete did not complete for " + SELF:FileName}
            ENDIF
            RETURN succeeded
        CATCH ex AS Exception
            SELF:_dbfError(ex, Subcodes.ERDD_DATATYPE, Gencode.EG_DATATYPE, "DBFVFP.Delete", FALSE)
            errorToRestore := RuntimeState.LastRddError
            RETURN FALSE
        FINALLY
            TRY
                IF transaction != NULL
                    transaction:Dispose()
                    DbcSessionTransactionManager.RefreshAreaStreams()
                ENDIF
            FINALLY
                TRY
                    context:RestoreAndClose()
                FINALLY
                    IF errorToRestore != NULL
                        RuntimeState.LastRddError := errorToRestore
                    ENDIF
                END TRY
            END TRY
        END TRY

    PRIVATE METHOD PrepareUpdateCascadeAreas(context AS DbcRiWriteContext, changedTags AS List<CdxTag>, ;
        visited AS HashSet<STRING>) AS VOID
        IF SELF:_cascadeUpdate == NULL .OR. changedTags:Count == 0
            RETURN
        ENDIF
        VAR path := Path.GetFullPath(SELF:FileName)
        VAR pending := List<CdxTag>{}
        FOREACH VAR tag IN changedTags
            VAR key := path + "|" + tag:OrderName
            IF visited:Add(key)
                pending:Add(tag)
            ENDIF
        NEXT
        IF pending:Count == 0
            RETURN
        ENDIF
        VAR workareas := RuntimeState.DataSession
        VAR previous := workareas:CurrentWorkareaNO
        TRY
            FOREACH VAR rule IN SELF:_cascadeUpdate
                VAR parentTag := SELF:RequireRiTag(rule:Key:ParentTag)
                IF !pending:Any({tag => String.Equals(tag:OrderName, parentTag:OrderName, StringComparison.OrdinalIgnoreCase)})
                    LOOP
                ENDIF
                IF !parentTag:Candidate .OR. parentTag:IsConditional
                    THROW Error{"Invalid referential integrity parent tag: " + parentTag:OrderName}
                ENDIF
                VAR childPath := Path.GetFullPath(Path.Combine(Path.GetDirectoryName(rule:Value:Database:FileName), rule:Value:Path))
                VAR childArea := SELF:FindOrOpenRiArea(context, childPath)
                VAR childTag := childArea:RequireRiTag(rule:Key:ChildTag)
                VAR childColumn := childArea:RequireRiColumn(childTag)
                IF childTag:IsConditional .OR. (!childTag:Candidate .AND. childTag:Unique) .OR. ;
                    childTag:KeyType != parentTag:KeyType
                    THROW Error{"Incompatible referential integrity tag: " + rule:Key:ChildTag}
                ENDIF
                childArea:PrepareUpdateCascadeAreas(context, childArea:GetCascadeTagsForField(childColumn:Ordinal), visited)
                workareas:CurrentWorkareaNO := previous
            NEXT
        FINALLY
            workareas:CurrentWorkareaNO := previous
        END TRY
        RETURN

    PRIVATE METHOD UpdateCascadeChildren(parentTag AS CdxTag, oldValue AS OBJECT, newValue AS OBJECT, ;
        context AS DbcRiWriteContext, transaction AS DbcWriteTransactionScope, selfRelations AS LOGIC) AS VOID
        IF oldValue == NULL .OR. oldValue == DBNull.Value
            RETURN
        ENDIF
        VAR workareas := RuntimeState.DataSession
        VAR previous := workareas:CurrentWorkareaNO
        TRY
            FOREACH VAR rule IN SELF:_cascadeUpdate
                IF (rule:Value:ObjectID == SELF:oDbcTable:ObjectID) != selfRelations
                    LOOP
                ENDIF
                VAR tag := SELF:RequireRiTag(rule:Key:ParentTag)
                IF !String.Equals(tag:OrderName, parentTag:OrderName, StringComparison.OrdinalIgnoreCase)
                    LOOP
                ENDIF
                IF !tag:Candidate .OR. tag:IsConditional
                    THROW Error{"Invalid referential integrity parent tag: " + tag:OrderName}
                ENDIF
                VAR childPath := Path.GetFullPath(Path.Combine(Path.GetDirectoryName(rule:Value:Database:FileName), rule:Value:Path))
                VAR childArea := context:FindArea(childPath)
                IF childArea == NULL
                    THROW Error{"Cascade update table was not enlisted: " + childPath}
                ENDIF
                workareas:CurrentWorkareaNO := childArea:Area
                IF !childArea:GoCold()
                    THROW Error{"Could not flush cascade update table: " + childPath}
                ENDIF
                VAR childTag := childArea:RequireRiTag(rule:Key:ChildTag)
                VAR childColumn := childArea:RequireRiColumn(childTag)
                IF childTag:IsConditional .OR. (!childTag:Candidate .AND. childTag:Unique) .OR. ;
                    childTag:KeyType != tag:KeyType
                    THROW Error{"Incompatible referential integrity tag: " + rule:Key:ChildTag}
                ENDIF
                IF oldValue IS STRING VAR oldText .AND. oldText:TrimEnd(c' '):Length > childColumn:Length
                    LOOP
                ENDIF
                VAR records := childTag:GetLiveRiRecords(oldValue)
                FOREACH VAR recordNumber IN records
                    IF context:HasUpdate(childArea, recordNumber, childColumn:Ordinal, newValue)
                        LOOP
                    ENDIF
                    IF !childArea:GoTo(recordNumber)
                        THROW Error{"Could not read cascade update record " + recordNumber:ToString() + " in " + childPath}
                    ENDIF
                    IF newValue IS STRING VAR newText .AND. newText:TrimEnd(c' '):Length > childColumn:Length
                        THROW Error{"Cascade update key does not fit in " + childColumn:ColumnName}
                    ENDIF
                    IF !childArea:CanStoreCascadeKey(childColumn, childTag, tag, newValue)
                        THROW Error{"Cascade update key cannot be stored without changing its value in " + childColumn:ColumnName}
                    ENDIF
                    LOCAL assigned := FALSE AS LOGIC
                    LOCAL updated := FALSE AS LOGIC
                    IF Object.ReferenceEquals(childArea, SELF)
                        updated := childArea:EditSelfCascadeRecord( ;
                            { => assigned := childArea:PutValue(childColumn:Ordinal, newValue) }, context, transaction)
                    ELSE
                        updated := childArea:EditRecordInternal( ;
                            { => assigned := childArea:PutValue(childColumn:Ordinal, newValue) }, context, transaction)
                    ENDIF
                    IF !updated .OR. !assigned
                        THROW Error{"Cascade update failed for record " + recordNumber:ToString() + " in " + childPath}
                    ENDIF
                NEXT
                workareas:CurrentWorkareaNO := previous
            NEXT
        FINALLY
            workareas:CurrentWorkareaNO := previous
        END TRY
        RETURN

    PRIVATE METHOD EditSelfCascadeRecord(assignments AS System.Action, context AS DbcRiWriteContext, ;
        transaction AS DbcWriteTransactionScope) AS LOGIC
        VAR newMemoBlocks := SELF:_newMemoBlocks
        VAR oldMemoBlocks := SELF:_oldMemoBlocks
        SELF:_newMemoBlocks := NULL
        SELF:_oldMemoBlocks := NULL
        TRY
            RETURN SELF:EditRecordInternal(assignments, context, transaction)
        FINALLY
            SELF:_newMemoBlocks := newMemoBlocks
            SELF:_oldMemoBlocks := oldMemoBlocks
        END TRY

    PRIVATE METHOD PrepareCascadeAreas(context AS DbcRiWriteContext, visited AS HashSet<STRING>) AS VOID
        VAR path := Path.GetFullPath(SELF:FileName)
        IF !visited:Add(path) .OR. SELF:_cascadeDelete == NULL
            RETURN
        ENDIF
        VAR workareas := RuntimeState.DataSession
        VAR previous := workareas:CurrentWorkareaNO
        TRY
            FOREACH VAR rule IN SELF:_cascadeDelete
                VAR childPath := Path.GetFullPath(Path.Combine(Path.GetDirectoryName(rule:Value:Database:FileName), rule:Value:Path))
                VAR childArea := SELF:FindOrOpenRiArea(context, childPath)
                childArea:PrepareCascadeAreas(context, visited)
                workareas:CurrentWorkareaNO := previous
            NEXT
        FINALLY
            workareas:CurrentWorkareaNO := previous
        END TRY
        RETURN

    PRIVATE METHOD DeleteRiRow(context AS DbcRiWriteContext) AS LOGIC
        VAR workareas := RuntimeState.DataSession
        VAR previous := workareas:CurrentWorkareaNO
        VAR pending := Stack<DbcRiDeleteFrame>{}
        pending:Push(DbcRiDeleteFrame{SELF, SELF:RecNo})
        TRY
            WHILE pending:Count > 0
                VAR frame := pending:Peek()
                VAR area := frame:Area
                workareas:CurrentWorkareaNO := area:Area
                IF !frame:Expanded
                    IF !area:_CheckReadOnlyWrite()
                        THROW Error{"Cascade delete is not allowed on the read-only table: " + area:FileName}
                    ENDIF
                    area:ForceRel()
                    IF !area:GoTo(frame:RecordNumber)
                        THROW Error{"Could not read cascade record " + frame:RecordNumber:ToString() + " in " + area:FileName}
                    ENDIF
                    IF !area:_readRecord() .OR. !area:_isValid .OR. area:_Deleted
                        pending:Pop()
                        LOOP
                    ENDIF
                    VAR rowKey := Path.GetFullPath(area:FileName):ToUpperInvariant() + "|" + frame:RecordNumber:ToString()
                    IF !context:VisitedRows:Add(rowKey)
                        pending:Pop()
                        LOOP
                    ENDIF
                    area:ValidateParentRestriction(area:_restrictDelete, FALSE)
                    frame:Children := area:GetCascadeDeleteChildren(context)
                    frame:Expanded := TRUE
                    FOR VAR index := frame:Children:Count - 1 DOWNTO 0
                        VAR child := frame:Children[index]
                        pending:Push(DbcRiDeleteFrame{child:Key, child:Value})
                    NEXT
                ELSE
                    IF !area:GoTo(frame:RecordNumber)
                        THROW Error{"Could not restore cascade record " + frame:RecordNumber:ToString() + " in " + area:FileName}
                    ENDIF
                    IF area:_readRecord() .AND. area:_isValid .AND. !area:_Deleted .AND. !area:DeleteRiRecordDirect()
                        THROW Error{"Could not delete record " + frame:RecordNumber:ToString() + " from " + area:FileName}
                    ENDIF
                    pending:Pop()
                ENDIF
            END
            RETURN TRUE
        FINALLY
            workareas:CurrentWorkareaNO := previous
        END TRY

    PRIVATE METHOD GetCascadeDeleteChildren(context AS DbcRiWriteContext) AS List<KeyValuePair<DBFVFP,DWORD>>
        VAR children := List<KeyValuePair<DBFVFP,DWORD>>{}
        IF SELF:_cascadeDelete == NULL
            RETURN children
        ENDIF
        VAR workareas := RuntimeState.DataSession
        VAR previous := workareas:CurrentWorkareaNO
        TRY
            FOREACH VAR rule IN SELF:_cascadeDelete
                VAR parentTag := SELF:RequireRiTag(rule:Key:ParentTag)
                IF !parentTag:Candidate
                    THROW Error{"Invalid referential integrity parent tag: " + parentTag:OrderName}
                ENDIF
                IF SELF:_NullColumn != NULL
                    SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
                ENDIF
                VAR value := SELF:GetRiKeyValue(parentTag, SELF:_RecordBuffer)
                IF value == NULL .OR. value == DBNull.Value
                    LOOP
                ENDIF

                VAR childPath := Path.GetFullPath(Path.Combine(Path.GetDirectoryName(rule:Value:Database:FileName), rule:Value:Path))
                LOCAL childArea := context:FindArea(childPath) AS DBFVFP
                IF childArea == NULL
                    THROW Error{"Cascade table was not enlisted: " + childPath}
                ENDIF
                workareas:CurrentWorkareaNO := childArea:Area
                IF !childArea:GoCold()
                    THROW Error{"Could not flush cascade table: " + childPath}
                ENDIF
                VAR childTag := childArea:RequireRiTag(rule:Key:ChildTag)
                VAR childColumn := childArea:FindRiColumn(childTag)
                IF childTag:IsConditional .OR. (!childTag:Candidate .AND. childTag:Unique) .OR. ;
                    childTag:KeyType != parentTag:KeyType
                    THROW Error{"Incompatible referential integrity tag: " + rule:Key:ChildTag}
                ENDIF
                IF childColumn != NULL .AND. value IS STRING VAR text .AND. text:TrimEnd(c' '):Length > childColumn:Length
                    LOOP
                ENDIF
                VAR records := childTag:GetLiveRiRecords(value)
                FOREACH VAR recordNumber IN records
                    children:Add(KeyValuePair<DBFVFP,DWORD>{childArea, recordNumber})
                NEXT
            NEXT
            RETURN children
        FINALLY
            workareas:CurrentWorkareaNO := previous
        END TRY

    PRIVATE METHOD DeleteRiRecordDirect() AS LOGIC
        RETURN SUPER:Delete()

    PRIVATE METHOD FindOrOpenRiArea(context AS DbcRiWriteContext, path AS STRING) AS DBFVFP
        VAR area := context:FindArea(path)
        LOCAL opened := FALSE AS LOGIC
        IF area == NULL
            VAR workareas := RuntimeState.DataSession
            FOREACH VAR number IN workareas:OpenAliases:Values
                IF workareas:GetRDD(number) IS DBFVFP VAR fox .AND. ;
                    String.Equals(Path.GetFullPath(fox:FileName), path, StringComparison.OrdinalIgnoreCase)
                    area := fox
                    EXIT
                ENDIF
            NEXT
            IF area == NULL
                opened := CoreDb.UseArea(TRUE, "DBFVFP", path, "_RI" + Guid.NewGuid():ToString("N"):Substring(0, 7), TRUE, FALSE)
                IF !opened
                    THROW Error{"Could not open referential integrity table: " + path}
                ENDIF
                area := (DBFVFP)workareas:CurrentWorkarea
            ENDIF
            context:AddArea(area, opened)
        ENDIF
        RETURN area

    PRIVATE METHOD ValidateParentRestriction(rules AS KeyValuePair<DbcRelation,DbcTable>[], editing AS LOGIC) AS VOID
        IF rules == NULL
            RETURN
        ENDIF
        FOREACH VAR rule IN rules
            VAR tag := SELF:RequireRiTag(rule:Key:ParentTag)
            IF !tag:Candidate
                THROW Error{"Invalid referential integrity parent tag: " + tag:OrderName}
            ENDIF
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
            ENDIF
            VAR original := SELF:GetRiKeyValue(tag, SELF:_RecordBuffer)
            IF original == NULL .OR. original == DBNull.Value
                LOOP
            ENDIF
            IF editing
                VAR staged := SELF:GetRiKeyValue(tag, SELF:_ruleBuffer)
                IF tag:RiKeysEqual(original, staged)
                    LOOP
                ENDIF
            ENDIF
            IF SELF:HasRiMatch(rule:Value, rule:Key:ChildTag, tag, original, FALSE)
                THROW Error{IIF(editing, "Update", "Delete") + " restrict rule violated for " + SELF:oDbcTable:ObjectName + "."}
            ENDIF
        NEXT
        RETURN

    PRIVATE METHOD IsBuilderTrigger(table AS DbcTable, propertyId AS DatabasePropertyType, operation AS STRING) AS LOGIC
        VAR trigger := table:Properties:GetValue<STRING>(propertyId)
        RETURN String.Equals(trigger?:Trim(), "__ri_" + operation + "_" + table:ObjectName:Replace(c' ', c'_') + "()", StringComparison.OrdinalIgnoreCase)

    PRIVATE METHOD ValidateRestrictInsert(editing AS LOGIC) AS VOID
        IF !IIF(editing, SELF:_riUpdateTrigger, SELF:_riInsertTrigger) .OR. SELF:_restrictInsert == NULL
            RETURN
        ENDIF
        FOREACH VAR relation IN SELF:_restrictInsert
            VAR childTag := SELF:RequireRiTag(relation:ChildTag)
            VAR value := SELF:GetRiKeyValue(childTag, SELF:_ruleBuffer)
            IF editing
                IF SELF:_NullColumn != NULL
                    SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
                ENDIF
                VAR oldValue := SELF:GetRiKeyValue(childTag, SELF:_RecordBuffer)
                IF childTag:RiKeysEqual(value, oldValue)
                    LOOP
                ENDIF
            ENDIF
            IF value == NULL .OR. value == DBNull.Value .OR. !SELF:HasRiParent(relation, childTag, value)
                VAR failure := Error{"Insert restrict rule violated for " + SELF:oDbcTable:ObjectName + "."}
                failure:SubCode := 1539u
                THROW failure
            ENDIF
        NEXT
        RETURN

    PRIVATE METHOD RequireRiTag(name AS STRING) AS CdxTag
        IF !SELF:_indexList:Bags:Any({ bag => bag:Structural })
            VAR previous := SELF:_indexList:CurrentOrder
            TRY
                SELF:OpenStructuralIndex()
            FINALLY
                SELF:_indexList:CurrentOrder := previous
            END TRY
        ENDIF
        FOREACH VAR bag IN SELF:_indexList:Bags
            IF bag:Structural
                VAR tag := bag:Tags:FirstOrDefault({ item => String.Equals(item:OrderName, name, StringComparison.OrdinalIgnoreCase) })
                IF tag != NULL
                    RETURN tag
                ENDIF
            ENDIF
        NEXT
        THROW Error{"Missing structural tag for referential integrity: " + name}

    PRIVATE METHOD RequireRiColumn(tag AS CdxTag) AS DbfColumn
        VAR column := SELF:FindRiColumn(tag)
        IF column == NULL
            THROW Error{"Unsupported referential integrity key: " + tag:Expression}
        ENDIF
        RETURN column

    PRIVATE METHOD FindRiColumn(tag AS CdxTag) AS DbfColumn
        VAR fieldNumber := SELF:FieldIndex(tag:Expression:Trim())
        IF fieldNumber <= 0
            RETURN NULL
        ENDIF
        RETURN SELF:_GetColumn(fieldNumber) ASTYPE DbfColumn

    PRIVATE METHOD GetRiKeyValue(tag AS CdxTag, recordBuffer AS BYTE[]) AS OBJECT
        VAR column := SELF:FindRiColumn(tag)
        IF column != NULL .AND. SELF:_NullColumn == NULL
            RETURN column:GetValue(recordBuffer)
        ENDIF
        VAR previousRuleBuffer := SELF:_ruleBuffer
        VAR previousValueBuffer := IIF(previousRuleBuffer != NULL, previousRuleBuffer, SELF:_RecordBuffer)
        IF column != NULL
            TRY
                SELF:_NullColumn:GetValue(recordBuffer)
                RETURN column:GetValue(recordBuffer)
            FINALLY
                SELF:_NullColumn:GetValue(previousValueBuffer)
            END TRY
        ENDIF
        VAR workareas := RuntimeState.DataSession
        VAR previousWorkarea := workareas:CurrentWorkareaNO
        TRY
            SELF:_ruleBuffer := recordBuffer
            workareas:CurrentWorkareaNO := SELF:Area
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(recordBuffer)
            ENDIF
            RETURN SELF:EvalBlock(tag:KeyCodeBlock)
        FINALLY
            SELF:_ruleBuffer := previousRuleBuffer
            workareas:CurrentWorkareaNO := previousWorkarea
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(previousValueBuffer)
            ENDIF
        END TRY

    PRIVATE METHOD GetRiColumnValue(column AS DbfColumn, recordBuffer AS BYTE[]) AS OBJECT
        VAR previousValueBuffer := IIF(SELF:_ruleBuffer != NULL, SELF:_ruleBuffer, SELF:_RecordBuffer)
        TRY
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(recordBuffer)
            ENDIF
            RETURN column:GetValue(recordBuffer)
        FINALLY
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(previousValueBuffer)
            ENDIF
        END TRY

    PRIVATE METHOD CanStoreCascadeKey(column AS DbfColumn, childTag AS CdxTag, parentTag AS CdxTag, ;
        value AS OBJECT) AS LOGIC
        VAR buffer := (BYTE[])SELF:_RecordBuffer:Clone()
        VAR previousValueBuffer := IIF(SELF:_ruleBuffer != NULL, SELF:_ruleBuffer, SELF:_RecordBuffer)
        TRY
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(buffer)
            ENDIF
            IF !column:PutValue(value, buffer)
                RETURN FALSE
            ENDIF
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:PutValue(0, buffer)
            ENDIF
            VAR storedValue := column:GetValue(buffer)
            RETURN parentTag:RiKeysEqual(value, storedValue) .AND. childTag:RiKeysEqual(value, storedValue)
        FINALLY
            IF SELF:_NullColumn != NULL
                SELF:_NullColumn:GetValue(previousValueBuffer)
            ENDIF
        END TRY

    PRIVATE METHOD HasRiParent(relation AS DbcRelation, childTag AS CdxTag, value AS OBJECT) AS LOGIC
        VAR database := SELF:oDbcTable:Database
        VAR parent := database:FindTable(relation:ParentTable)
        RETURN SELF:HasRiMatch(parent, relation:ParentTag, childTag, value, TRUE)

    PRIVATE METHOD HasRiMatch(table AS DbcTable, tagName AS STRING, sourceTag AS CdxTag, value AS OBJECT, requireCandidate AS LOGIC) AS LOGIC
        IF table == NULL
            THROW Error{"Missing table in referential integrity rule for " + SELF:oDbcTable:ObjectName}
        ENDIF
        VAR path := Path.GetFullPath(Path.Combine(Path.GetDirectoryName(table:Database:FileName), table:Path))
        VAR areas := RuntimeState.DataSession
        VAR previous := areas:CurrentWorkareaNO
        LOCAL opened := FALSE AS LOGIC
        TRY
            LOCAL target := NULL AS DBFVFP
            IF table:ObjectID == SELF:oDbcTable:ObjectID
                target := SELF
            ELSE
                FOREACH VAR number IN areas:OpenAliases:Values
                    IF areas:GetRDD(number) IS DBFVFP VAR fox .AND. ;
                        String.Equals(Path.GetFullPath(fox:FileName), path, StringComparison.OrdinalIgnoreCase)
                        target := fox
                        EXIT
                    ENDIF
                NEXT
            ENDIF
            IF target == NULL
                opened := CoreDb.UseArea(TRUE, "DBFVFP", path, "_RI" + Guid.NewGuid():ToString("N"):Substring(0, 7), TRUE, TRUE)
                IF !opened
                    THROW Error{"Could not open referential integrity table: " + path}
                ENDIF
                target := (DBFVFP)areas:CurrentWorkarea
            ENDIF
            IF !requireCandidate .AND. !target:GoCold()
                THROW Error{"Could not flush referential integrity table: " + path}
            ENDIF
            VAR tag := target:RequireRiTag(tagName)
            IF (requireCandidate .AND. !tag:Candidate) .OR. tag:IsConditional .OR. ;
                (!tag:Candidate .AND. tag:Unique) .OR. tag:KeyType != sourceTag:KeyType
                THROW Error{"Incompatible referential integrity tag: " + tagName}
            ENDIF
            VAR column := target:FindRiColumn(tag)
            IF column != NULL .AND. value IS STRING VAR text .AND. text:TrimEnd(c' '):Length > column:Length
                RETURN FALSE
            ENDIF
            RETURN tag:HasLiveRiKey(value)
        FINALLY
            TRY
                IF opened
                    CoreDb.CloseArea()
                ENDIF
            FINALLY
                areas:CurrentWorkareaNO := previous
            END TRY
        END TRY

    INTERNAL METHOD IsPrimaryTag(tag AS STRING) AS LOGIC
        RETURN String.Equals(SELF:oDbcTable?:Properties:GetValue<STRING>(DatabasePropertyType.PrimaryKey), tag, StringComparison.OrdinalIgnoreCase)

    INTERNAL METHOD IsCatalogCandidateTag(tag AS STRING) AS LOGIC
        RETURN SELF:IsPrimaryTag(tag) .OR. (SELF:oDbcTable != NULL .AND. ;
            SELF:oDbcTable:Indexes:Any({entry => String.Equals(entry:ObjectName, tag, StringComparison.OrdinalIgnoreCase) .AND. ;
                entry:Properties:GetValue<LOGIC>(DatabasePropertyType.IsUnique)}))

    INTERNAL METHOD IsCursorCandidateTag(tag AS STRING) AS LOGIC
        RETURN SELF:OpenInfo:CursorCandidateTags != NULL .AND. SELF:OpenInfo:CursorCandidateTags:Contains(tag)

    OVERRIDE METHOD OrderCreate(info AS DbOrderCreateInfo) AS LOGIC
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
        VAR bag := SELF:CandidateBag()
        IF bag == NULL
            RETURN NULL
        ENDIF
        RETURN CandidateWriteLock{bag}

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

    OVERRIDE METHOD GoCold() AS LOGIC
        IF SELF:_validatingRule
            THROW Error{"A CHECK rule cannot move or flush its own record"}
        ENDIF
        RETURN SUPER:GoCold()

    OVERRIDE PROTECTED METHOD _writeRecord() AS LOGIC
        // Write VFP Null flags, if any
        IF SELF:_NullColumn != NULL .AND. ! SELF:_ReadOnly
            SELF:_NullColumn:PutValue(0, SELF:_RecordBuffer)
        ENDIF
        RETURN SUPER:_writeRecord()
END CLASS

INTERNAL SEALED CLASS DbcRiUpdateChange
    INTERNAL PROPERTY Tag AS CdxTag AUTO
    INTERNAL PROPERTY OldValue AS OBJECT AUTO
    INTERNAL PROPERTY NewValue AS OBJECT AUTO

    INTERNAL CONSTRUCTOR(tag AS CdxTag, oldValue AS OBJECT, newValue AS OBJECT)
        SELF:Tag := tag
        SELF:OldValue := oldValue
        SELF:NewValue := newValue
        RETURN
END CLASS

INTERNAL SEALED CLASS DbcRiDeleteFrame
    INTERNAL PROPERTY Area AS DBFVFP AUTO
    INTERNAL PROPERTY RecordNumber AS DWORD AUTO
    INTERNAL PROPERTY Children AS List<KeyValuePair<DBFVFP,DWORD>> AUTO
    INTERNAL PROPERTY Expanded AS LOGIC AUTO

    INTERNAL CONSTRUCTOR(area AS DBFVFP, recordNumber AS DWORD)
        SELF:Area := area
        SELF:RecordNumber := recordNumber
        SELF:Children := NULL
        SELF:Expanded := FALSE
        RETURN
END CLASS

INTERNAL SEALED CLASS DbcRiWriteContext
    INTERNAL PROPERTY RootArea AS DBFVFP AUTO
    INTERNAL PROPERTY PreviousWorkareaNo AS DWORD AUTO
    INTERNAL PROPERTY Areas AS Dictionary<STRING,DBFVFP> AUTO
    INTERNAL PROPERTY Participants AS List<IRdd> AUTO
    INTERNAL PROPERTY OpenedAreas AS List<DBFVFP> AUTO
    INTERNAL PROPERTY Positions AS Dictionary<STRING,DbcRiWorkareaPosition> AUTO
    INTERNAL PROPERTY VisitedRows AS HashSet<STRING> AUTO
    INTERNAL PROPERTY UpdatedValues AS Dictionary<STRING,OBJECT> AUTO
    INTERNAL PROPERTY CascadeUpdates AS Dictionary<STRING,OBJECT> AUTO

    INTERNAL CONSTRUCTOR(root AS DBFVFP, previousArea AS DWORD)
        SELF:RootArea := root
        SELF:PreviousWorkareaNo := previousArea
        SELF:Areas := Dictionary<STRING,DBFVFP>{StringComparer.OrdinalIgnoreCase}
        SELF:Participants := List<IRdd>{}
        SELF:OpenedAreas := List<DBFVFP>{}
        SELF:Positions := Dictionary<STRING,DbcRiWorkareaPosition>{StringComparer.OrdinalIgnoreCase}
        SELF:VisitedRows := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        SELF:UpdatedValues := Dictionary<STRING,OBJECT>{StringComparer.OrdinalIgnoreCase}
        SELF:CascadeUpdates := Dictionary<STRING,OBJECT>{StringComparer.OrdinalIgnoreCase}
        SELF:AddArea(root, FALSE)
        RETURN

    INTERNAL METHOD FindArea(path AS STRING) AS DBFVFP
        IF SELF:Areas:TryGetValue(Path.GetFullPath(path), OUT VAR area)
            RETURN area
        ENDIF
        RETURN NULL

    INTERNAL METHOD AddArea(area AS DBFVFP, opened AS LOGIC) AS VOID
        VAR path := Path.GetFullPath(area:FileName)
        IF opened
            SELF:OpenedAreas:Add(area)
        ENDIF
        IF !SELF:Areas:ContainsKey(path)
            SELF:Areas:Add(path, area)
            SELF:Participants:Add(area)
            IF !Object.ReferenceEquals(area, SELF:RootArea) .AND. !opened
                SELF:Positions:Add(path, DbcRiWorkareaPosition{area})
            ENDIF
        ENDIF
        RETURN

    INTERNAL METHOD GetParticipants() AS IRdd[]
        VAR result := IRdd[]{SELF:Participants:Count}
        FOR LOCAL index := 0 AS INT TO SELF:Participants:Count - 1
            result[index] := SELF:Participants[index]
        NEXT
        RETURN result

    INTERNAL METHOD HasUpdate(area AS DBFVFP, recordNumber AS DWORD, ordinal AS INT, value AS OBJECT) AS LOGIC
        VAR key := Path.GetFullPath(area:FileName):ToUpperInvariant() + "|" + ;
            recordNumber:ToString() + "|" + ordinal:ToString()
        IF SELF:UpdatedValues:TryGetValue(key, OUT VAR existing)
            IF !Object.Equals(existing, value)
                THROW Error{"Conflicting referential integrity update values for " + area:FileName}
            ENDIF
            RETURN TRUE
        ENDIF
        RETURN FALSE

    INTERNAL METHOD MarkUpdate(area AS DBFVFP, recordNumber AS DWORD, ordinal AS INT, value AS OBJECT) AS LOGIC
        IF SELF:HasUpdate(area, recordNumber, ordinal, value)
            RETURN FALSE
        ENDIF
        VAR key := Path.GetFullPath(area:FileName):ToUpperInvariant() + "|" + ;
            recordNumber:ToString() + "|" + ordinal:ToString()
        SELF:UpdatedValues:Add(key, value)
        RETURN TRUE

    INTERNAL METHOD MarkCascadeUpdate(area AS DBFVFP, recordNumber AS DWORD, tag AS CdxTag, value AS OBJECT) AS LOGIC
        VAR key := Path.GetFullPath(area:FileName):ToUpperInvariant() + "|" + ;
            recordNumber:ToString() + "|" + tag:OrderName
        IF SELF:CascadeUpdates:TryGetValue(key, OUT VAR existing)
            IF !tag:RiKeysEqual(existing, value)
                THROW Error{"Conflicting referential integrity key values for " + area:FileName + "." + tag:OrderName}
            ENDIF
            RETURN FALSE
        ENDIF
        SELF:CascadeUpdates:Add(key, value)
        RETURN TRUE

    INTERNAL METHOD RestoreAndClose() AS VOID
        VAR workareas := RuntimeState.DataSession
        TRY
            FOREACH VAR position IN SELF:Positions:Values
                workareas:CurrentWorkareaNO := position:Area:Area
                position:Restore()
            NEXT
            FOR VAR index := SELF:OpenedAreas:Count - 1 DOWNTO 0
                VAR area := SELF:OpenedAreas[index]
                workareas:CurrentWorkareaNO := area:Area
                IF !DbcSessionTransactionManager.DeferAreaClose(area)
                    CoreDb.CloseArea()
                ENDIF
            NEXT
        FINALLY
            workareas:CurrentWorkareaNO := SELF:PreviousWorkareaNo
        END TRY
        RETURN
END CLASS

INTERNAL SEALED CLASS DbcRiWorkareaPosition
    INTERNAL PROPERTY Area AS DBFVFP AUTO
    INTERNAL PROPERTY RecordNumber AS DWORD AUTO
    INTERNAL PROPERTY WasBof AS LOGIC AUTO
    INTERNAL PROPERTY WasEof AS LOGIC AUTO

    INTERNAL CONSTRUCTOR(area AS DBFVFP)
        SELF:Area := area
        SELF:RecordNumber := area:RecNo
        SELF:WasBof := area:BoF
        SELF:WasEof := area:EoF
        RETURN

    INTERNAL METHOD Restore() AS VOID
        IF SELF:WasEof
            SELF:Area:GoTo(SELF:Area:RecCount + 1u)
        ELSEIF SELF:WasBof
            SELF:Area:GoTo(0u)
        ELSE
            SELF:Area:GoTo(SELF:RecordNumber)
        ENDIF
        RETURN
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

