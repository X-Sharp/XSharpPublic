//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
// functions used by the compiler.
// These functions allow the assignment to an array to be interpreted as an array fill.
// This also contains the push / pop code to allow access to WITH variables outside of the
// function where they are declared.

USING XSharp.RDD
USING System.Collections.Generic
USING XSharp.RDD.Support
USING XSharp.Internal
USING XSharp.Data.Sql
USING XSharp.Data.Query
USING XSharp.RDD.Enums

/// </summary>
/// <include file="VFPDocs.xml" path="Runtimefunctions/dbgetprop/*" />
/// <seealso cref="DbSetProp" />
/// <seealso cref="DbcDatabase" />
/// <seealso cref="DbcTable" />
/// <seealso cref="DbcView" />
/// <seealso cref="DbcConnection" />
/// <seealso cref="DbcField" />
[FoxProFunction("DBGETPROP", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION DbGetProp( cName AS STRING, cType AS STRING, cProperty AS STRING)  AS USUAL
    IF ! Dbc.IsValidObjectType(cType)
        THROW Error.ArgumentError(__FUNCTION__, nameof(cType), __VfpStr(VFPErrors.VFP_INVALID_DB_OBJECT, cType))
    ENDIF
    IF ! Dbc.IsValidPropertyName(cProperty)

        THROW Error.ArgumentError(__FUNCTION__, nameof(cProperty), __VfpStr(VFPErrors.VFP_INVALID_DB_PROPERTY_NAME, cProperty))
    ENDIF
    VAR oDb := Dbc.GetCurrent()
    IF oDb == NULL_OBJECT
        THROW Error.VoDbError(EG_DB, EDB_NODB,__FUNCTION__)
    ENDIF

    RETURN oDb:GetProp(cName, cType, cProperty)

/// <include file="VFPDocs.xml" path="Runtimefunctions/dbsetprop/*" />
/// <seealso cref="DbGetProp" />
/// <seealso cref="DbcDatabase" />
/// <seealso cref="DbcTable" />
/// <seealso cref="DbcView" />
/// <seealso cref="DbcConnection" />
/// <seealso cref="DbcField" />
[FoxProFunction("DBSETPROP", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION DbSetProp(cName AS STRING, cType AS STRING, cProperty AS STRING, ePropertyValue AS USUAL) AS USUAL
    IF ! Dbc.IsValidObjectType(cType)
        THROW Error.ArgumentError(__FUNCTION__, nameof(cType), __VfpStr(VFPErrors.VFP_INVALID_DB_OBJECT, cType))
    ENDIF
    IF ! Dbc.IsValidPropertyName(cProperty)
        THROW Error.ArgumentError(__FUNCTION__, nameof(cProperty),  __VfpStr(VFPErrors.VFP_INVALID_DB_PROPERTY_NAME, cProperty))
    ENDIF
    VAR oDb := Dbc.GetCurrent()
    IF oDb == NULL_OBJECT
        THROW Error.VoDbError(EG_NOTABLE, EDB_NOTABLE,__FUNCTION__)
    ENDIF
    RETURN oDb:SetProp(cName, cType, cProperty, ePropertyValue)

/// <include file="VFPDocs.xml" path="Runtimefunctions/dbc/*" />
/// <seealso cref="DbAlias" />
/// <seealso cref="DbUsed" />
[FoxProFunction("DBC", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Dbc() AS STRING
    LOCAL oDb := Dbc.GetCurrent() as DbcDatabase
    IF oDb != NULL
        RETURN oDb:FileName
    ENDIF
    RETURN String.Empty

/// <include file="VFPDocs.xml" path="Runtimefunctions/dbused/*" />
/// <seealso cref="DbAlias" />
/// <seealso cref="Dbc" />
[FoxProFunction("DBUSED", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION DbUsed( cDatabaseName AS STRING) AS LOGIC
    RETURN Dbc.IsUsed(cDatabaseName)

/// <include file="VFPDocs.xml" path="Runtimefunctions/dbalias/*" />
/// <seealso cref="DbUsed" />
/// <seealso cref="Dbc" />
[FoxProFunction("DBALIAS", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION DbAlias () AS STRING
    LOCAL oDb := Dbc.GetCurrent() as DbcDatabase
    IF oDb != NULL
        RETURN oDb:Name
    ENDIF
    RETURN String.Empty

#pragma options("az", ON)
/// <include file="VFPDocs.xml" path="Runtimefunctions/adatabases/*" />
[FoxArrayInputParameter(1)];
[FoxProFunction("ADATABASES", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION ADatabases(ArrayName AS USUAL) AS DWORD
    LOCAL aFoxArray AS __FoxArray
    IF ArrayName IS __FoxArray var aFox
        aFoxArray := aFox
    ELSE
        var cMessage := __VfpStr(VFPErrors.VFP_VARIABLE_NOT_ARRAY, nameof(ArrayName))
        THROW ArgumentException{cMessage}
    ENDIF
    local result := (DWORD) DbcManager.Databases:Count AS DWORD
    IF result > 0
        aFoxArray := __FoxRedim(aFoxArray, result, 2 )
        LOCAL nDb := 0 as DWORD
        FOREACH var db in DbcManager.Databases
            aFoxArray[nDb,0]   := db:Name
            aFoxArray[nDb,1]   := db:FileName
            nDb += 1
        NEXT
    ENDIF
    RETURN result
#pragma options("az", default)

/// <include file="VFPDocs.xml" path="Runtimefunctions/lock/*" />
[FoxProFunction("LOCK", FoxFunctionCategory.CursorAndTable, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Lock( cRecordNumberList, uArea) AS LOGIC CLIPPER
    SWITCH PCount()
    CASE 0
        RETURN RLock()
    CASE 1
        IF IsNil(cRecordNumberList)
            RETURN RLock()
        ENDIF
        RETURN RLock(cRecordNumberList)
    OTHERWISE
        IF IsNil(cRecordNumberList)
            RETURN IIF(IsNil(uArea), RLock(), RLock(uArea))
        ENDIF
        RETURN RLock((STRING) cRecordNumberList, IIF(IsNil(uArea), (USUAL) RuntimeState.CurrentWorkarea, uArea))
    END SWITCH

FUNCTION __DbFieldList(aFields AS ARRAY, lIncludeMemo AS LOGIC) AS ARRAY
    var fields := __DbFieldListHelper(aFields, "", "", lIncludeMemo)
    LOCAL acFields := {} AS ARRAY
    foreach var cField in fields
        AAdd(acFields, cField)
    NEXT
    RETURN acFields

FUNCTION __DbFieldWild(includedFields, excludedFields, lIncludeMemo) AS ARRAY CLIPPER
    var fields := __DbFieldListHelper({}, includedFields, excludedFields, lIncludeMemo)
    LOCAL acFields := XSharp.VFP.FieldWildArray{includedFields, excludedFields} AS ARRAY
    foreach var cField in fields
        AAdd(acFields, cField)
    NEXT
    RETURN acFields

/// <summary>
/// The result of FIELDS LIKE / FIELDS EXCEPT (__DbFieldWild). It remembers the patterns, so SCATTER and GATHER
/// can add the memo fields when their MEMO clause is not right after the FIELDS clause
/// (SCATTER MEMO NAME oData FIELDS EXCEPT cField).
/// </summary>
INTERNAL CLASS XSharp.VFP.FieldWildArray INHERIT __Array
    INTERNAL PROPERTY Included AS STRING AUTO GET PRIVATE SET
    INTERNAL PROPERTY Excluded AS STRING AUTO GET PRIVATE SET
    INTERNAL CONSTRUCTOR(uIncluded AS USUAL, uExcluded AS USUAL)
        SUPER()
        SELF:Included := IIF(IsString(uIncluded), (STRING) uIncluded, "")
        SELF:Excluded := IIF(IsString(uExcluded), (STRING) uExcluded, "")
END CLASS

INTERNAL FUNCTION __DbFieldListHelper(aFieldList AS ARRAY, cIncludedFields AS STRING, cExcludedFields AS STRING, lIncludeMemo AS LOGIC) AS IList<String>
    var aFields   := List<String>{}	// Contains aFieldList in UPPER case
    VAR allfields := List<string>{}	// Contains fields from DBF in UPPER case
    VAR selected := List<string>{}
    LOCAL lAll as LOGIC
    if ALen(aFieldList) > 0
        IF !String.IsNullOrEmpty(cIncludedFields) .or. !String.IsNullOrEmpty(cExcludedFields)
            Throw Error.ArgumentError(__FUNCTION__, "FIELDNAMES", __VfpStr(VFPErrors.VFP_INVALID_FIELD_SPEC))
        ENDIF
        foreach cField as STRING in aFieldList
            aFields:Add(cField:ToUpperInvariant())
        next
    ENDIF
    lAll := ALen(aFieldList) == 0 .and. String.IsNullOrEmpty(cIncludedFields)
    LOCAL ffCount as DWORD
    ffCount := FCount()
    FOR VAR nFld := 1u to ffCount
        LOCAL lInclude AS LOGIC
        LOCAL oVar := NULL AS OBJECT
        VoDb.FieldInfo( DBS_STRUCT, nFld, REF oVar)
        VAR oFld := (RddFieldInfo) oVar
        local fldName as STRING
        IF oFld:Alias != NULL
            fldName := oFld:Alias:ToUpperInvariant()
        ELSE
            fldName := oFld:Name:ToUpperInvariant()
        ENDIF
        SWITCH (STRING) oFld:FieldTypeStr
        CASE "M"
        CASE "G"
            lInclude := lIncludeMemo .or. aFields:IndexOf(fldName) > -1
        OTHERWISE
            lInclude := TRUE
        END SWITCH
        IF lInclude
            allfields:Add(fldName)
        ENDIF
    NEXT
    IF lAll
        selected:AddRange(allfields)
    ELSEIF ALen(aFieldList) > 0
        FOREACH cName AS STRING in aFieldList
            var cField := cName:ToUpper()
            IF allfields:IndexOf(cField) == -1
                Throw Error.ArgumentError(__FUNCTION__, "FIELDNAME", __VfpStr(VFPErrors.VFP_INVALID_FIELDNAME, cField))
            ENDIF
            selected:Add(cField)
        NEXT
    ENDIF
    IF ! String.IsNullOrEmpty(cIncludedFields)
        VAR aElements := __GetAllElements(cIncludedFields)
        FOREACH VAR cElement IN aElements
            FOREACH VAR cField in allfields
                IF selected:IndexOf(cField) == -1
                    IF Like(cElement, cField)
                        selected:Add(cField)
                    ENDIF
                ENDIF
            NEXT
        NEXT
    ENDIF
    IF ! String.IsNullOrEmpty(cExcludedFields)
        allfields:Clear()
        // now we only process the names that were selected before
        allfields:AddRange(selected)
        selected:Clear()
        VAR aElements := __GetAllElements(cExcludedFields)
        FOREACH VAR cField IN allfields
            LOCAL lExcluded := FALSE AS LOGIC
            FOREACH VAR cElement IN aElements
                IF Like(cElement, cField)
                    lExcluded := TRUE
                    EXIT
                ENDIF
            NEXT
            IF !lExcluded
                selected:Add(cField)
            ENDIF
        NEXT
    ENDIF
    return selected

/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/dbcopy/*" />
[NeedsAccessToLocals(FALSE)];
FUNCTION DbCopyFox(cTargetFile, cType, aFields, cbForCondition, ;
        cbWhileCondition, nNext,nRecord, lRest, nCodePage, cDbName, cLongTableName, lCdx, lNoOptimize)   AS LOGIC CLIPPER
    local cOutPutType as STRING
    LOCAL result as LOGIC
    EnforceType(REF lCdx, __UsualType.Logic)
    EnforceType(REF lRest, __UsualType.Logic)
    EnforceType(REF lNoOptimize, __UsualType.Logic)
    VAR aFieldNames := __BuildFieldList(aFields, TRUE)
    LOCAL acFields := {} AS ARRAY
    FOREACH var cField in aFieldNames
        acFields:Add(cField)
    NEXT
    cOutPutType := cType
    var cDelim := RuntimeState.DelimRDD
    VAR lOldOpt := __DbPushOptimize(lNoOptimize)
    TRY
        SWITCH cOutPutType:ToLower()
        CASE "csv"
            RuntimeState.DelimRDD := "CSV"
            if String.IsNullOrEmpty(System.IO.Path.GetExtension(cTargetFile))
                cTargetFile += ".csv"
            endif
            result := DbCopyDelim (cTargetFile, ",", acFields, cbForCondition, cbWhileCondition, nNext,nRecord, lRest)
        CASE "sdf"
            if String.IsNullOrEmpty(System.IO.Path.GetExtension(cTargetFile))
                cTargetFile += ".txt"
            endif
            result := DbCopySDF(cTargetFile, acFields, cbForCondition, cbWhileCondition, nNext,nRecord, lRest)
        CASE "dbf"
            result := DbCopy(cTargetFile, acFields, cbForCondition, cbWhileCondition, nNext,nRecord, lRest, RddSetDefault(),,,lCdx)
        CASE "foxplus"
        CASE "fox2x"
            result := DbCopy(cTargetFile, acFields, cbForCondition, cbWhileCondition, nNext,nRecord, lRest,"DBFCDX",,, lCdx)

        OTHERWISE
            // Other Formats
            // DIF,MOD,SYLK,WK1,WKS,WR1,WRK,XLS,XL5
            Throw NotSupportedException{__VfpStr(VFPErrors.VFP_INVALID_FORMAT, "output", cOutPutType)}
        END SWITCH
    FINALLY
        RuntimeState.DelimRDD   := cDelim
        __DbPopOptimize(lNoOptimize, lOldOpt)
    END TRY
    return result

/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/dbcopydelim/*" />
[NeedsAccessToLocals(FALSE)];
FUNCTION DbCopyDelimFox (cTargetFile, cDelim, cChar, aFields,  ;
        cbForCondition, cbWhileCondition, nNext,nRecord, lRest, nCodePage, lNoOptimize) ;
        AS LOGIC CLIPPER
    var acFields := {}
    foreach var cField in aFields
        AAdd(acFields, cField)
    NEXT
    IF IsString(cDelim)
        VAR sDelim := Upper(cDelim)
        if sDelim == "\TAB"
            cDelim := e"\t"
        elseif sDelim == "\BLANK"
            cDelim := " "
        endif
    ENDIF
    if !IsString(cChar)
        cChar := e"\""
    ENDIF
    RuntimeState.StringDelimiter := cChar
    VAR lOldOpt := __DbPushOptimize(lNoOptimize)
    TRY
        RETURN DbCopyDelim(cTargetFile, cDelim, acFields, cbForCondition, cbWhileCondition, nNext,nRecord, lRest)
    FINALLY
        __DbPopOptimize(lNoOptimize, lOldOpt)
    END TRY

[NeedsAccessToLocals(FALSE)];
[FoxArrayInputParameter(1)];
FUNCTION DbCopyToArray(uSource AS USUAL, aFieldList := NIL AS USUAL, cbForCondition := NIL AS USUAL, cbWhileCondition := NIL AS USUAL, nNext := NIL AS USUAL,nRecord := NIL AS USUAL, lRest := NIL AS USUAL, lNoOptimize := NIL AS USUAL) AS ARRAY strict
    // COPY TO ARRAY doed not have a MEMO keyword, so automatically include memo fields
    VAR aFields := __BuildFieldList(aFieldList, TRUE)
    LOCAL aResult := {} AS ARRAY
    LOCAL lMulti   AS LOGIC
    LOCAL nRows    AS DWORD
    LOCAL nColumns AS DWORD
    LOCAL aFox   := NULL  AS __FoxArray
    LOCAL aSource := NULL_ARRAY AS ARRAY
    IF IsArray(uSource) .AND. ALen(uSource) > 0
        // We support both FoxPro arrays and VO arrays
        aSource   := uSource
        IF aSource IS __FoxArray VAR aFox1
            aFox := aFox1
            aFox:__Fill(NIL)
            lMulti := aFox:MultiDimensional
            IF lMulti
                nRows    := (DWORD) aFox:Rows
                nColumns := (DWORD) aFox:Columns
            ELSE
                nRows    := 1
                nColumns := (DWORD) aFox:Length
            ENDIF
        ELSE
            lMulti := IsArray(aSource[1])
            IF lMulti
                nRows    := ALen(aSource)
                nColumns := ALen(aSource[1])
            ELSE
                nRows    := 1
                nColumns := ALen(aSource)
            ENDIF
        ENDIF
    ELSE
        lMulti    := TRUE
        nColumns  := FCount()
        nRows     := (DWORD) RecCount()
    ENDIF
    LOCAL cbAction AS CODEBLOCK
    DO WHILE aFields:Count > nColumns
        aFields:RemoveAt(aFields:Count-1)
    ENDDO
    cbAction :=  {|| AAdd(aResult, DbCopyToArraySingleRecord(aFields)), ALen(aResult) < nRows }
    DbEval( cbAction, cbForCondition, cbWhileCondition, nNext,nRecord, lRest, lNoOptimize )
    IF aSource != NULL_ARRAY
        nColumns  := Math.Min(nColumns, (DWORD) aFields:Count)
        IF aFox != NULL
            __FoxFillArray(aFox, NIL)
        ELSE
            AFill(aSource, NIL)
        ENDIF
        IF lMulti
            nRows := Math.Min(ALen(aResult), nRows)
            FOR VAR nRow := 1 TO nRows
                FOR VAR nCol := 1 TO nColumns
                    aSource[nRow, nCol] := aResult[nRow, nCol]
                NEXT
            NEXT
        ELSE
            aResult := aResult[1]
            FOR VAR nCol := 1 TO nColumns
                aSource[nCol] := aResult[nCol]
            NEXT
        ENDIF
        aResult := aSource
    ELSE
        VAR nResRows := ALen(aResult)
        IF nResRows > 0
            nColumns := (DWORD) aFields:Count
            aSource := __FoxArray{nResRows, nColumns}
            FOR VAR nRow := 1 TO nResRows
                VAR aRec := aResult[nRow]
                FOR VAR nCol := 1 TO nColumns
                    aSource[nRow, nCol] := aRec[nCol]
                NEXT
            NEXT
            aResult := aSource
        ELSE
            aResult := __FoxArray{0}
        ENDIF
    ENDIF
    RETURN aResult

INTERNAL FUNCTION DbCopyToArraySingleRecord(aFields as IList<string> ) AS ARRAY
    LOCAL result AS ARRAY
    result := ArrayNew(aFields:Count)
    FOR VAR i := 1 to aFields:Count
        result[i] := __FieldGet(aFields[i-1])
    NEXT
    RETURN result

[NeedsAccessToLocals(FALSE)];
FUNCTION DbAppendFromArray(aValues, aFieldList, cbForCondition) AS LOGIC CLIPPER
    IF ! IsArray(aValues)
        THROW Error.ArgumentError(__FUNCTION__ , nameof(aValues), __VfpStr(VFPErrors.VFP_MULTI_DIM_EXPECTED,nameof(aValues))  , 1, {aValues})
    ENDIF
    VAR aFields := __BuildFieldList(aFieldList, FALSE)
    LOCAL oForCondition   := NULL   AS ICodeblock
    IF cbForCondition IS ICodeblock
        oForCondition := (ICodeblock) cbForCondition
    ENDIF
    LOCAL source := (ARRAY)aValues AS ARRAY
    VAR buffer := __PrepareAppendFrom()
    IF buffer != NULL
        RETURN _DbThrowErrorOnFailure(__FUNCTION__, buffer:AppendProvisionalRows({ edits => __AppendArrayRows(source, aFields, oForCondition, edits) }))
    ENDIF
    RETURN __AppendArrayRows(source, aFields, oForCondition, NULL)

STATIC FUNCTION __AppendArrayRows(source AS ARRAY, aFields AS IList<STRING>, oForCondition AS ICodeblock, buffer AS IVfpBufferedDml) AS LOGIC
    VAR matrix := source ASTYPE __FoxArray
    VAR multi := matrix != NULL .AND. matrix:MultiDimensional
    VAR nested := !multi .AND. source:Length > 0 .AND. IsArray(source[1])
    VAR count := IIF(multi, matrix:Rows, IIF(nested .OR. source:Length == 0, (INT)source:Length, 1))
    VAR target := RuntimeState.Workareas:CurrentWorkarea
    LOCAL positions := NULL AS List<INT>
    IF buffer != NULL
        positions := List<INT>{aFields:Count}
        FOREACH VAR name IN aFields
            VAR pos := target:FieldIndex(name)
            IF pos == 0
                THROW Error.ArgumentError("DbAppendFromArray", "aFieldList", __VfpStr(VFPErrors.VFP_INVALID_FIELDNAME, name))
            ENDIF
            IF !target:GetField(pos):IsMemo
                positions:Add(pos)
            ENDIF
        NEXT
    ENDIF
    LOCAL accepted := 0 AS INT
    FOR VAR row := 1 TO count
        VAR values := source
        IF nested
            IF !IsArray(source[row])
                THROW Error.ArgumentError("DbAppendFromArray", "aValues", __VfpStr(VFPErrors.VFP_MULTI_DIM_EXPECTED, "aValues"), 1, {source})
            ENDIF
            values := (ARRAY)source[row]
        ENDIF
        VAR columns := IIF(multi, matrix:Columns, (INT)values:Length)
        IF buffer != NULL
            // A short array leaves the remaining columns blank, even when they have defaults.
            columns := Math.Min(columns, positions:Count)
            SqlWorkarea.AppendChecked(target, TRUE, { pos => TRUE })
        ELSE
            IF columns < aFields:Count
                THROW Error.ArgumentError("DbAppendFromArray", "aValues", __VfpStr(VFPErrors.VFP_SUBARRAY_TOO_SMALL), 1, {values})
            ENDIF
            columns := aFields:Count
            IF !DbAppend()
                RETURN FALSE
            ENDIF
        ENDIF
        LOCAL keep := FALSE AS LOGIC
        TRY
            FOR VAR i := 1 TO columns
                VAR value := IIF(multi, matrix[row, i], values[i])
                IF buffer == NULL
                    __FieldSet(aFields[i-1], value)
                ELSE
                    VAR pos := positions[i-1]
                    VAR field := target:GetField(pos)
                    // Logical placeholders leave integer fields untouched. Generated keys still check write access.
                    IF value:IsLogic .AND. field:FieldType == DbFieldType.Integer .AND. !field:IsAutoIncrement
                        LOOP
                    ENDIF
                    SqlWorkarea.PutValueChecked(target, pos, __ConvertImportValue(field, value, NULL))
                ENDIF
            NEXT
            IF oForCondition != NULL
                LOCAL uResult := oForCondition:EvalBlock() AS USUAL
                IF !IsLogic(uResult)
                    THROW Error.ArgumentError("DbAppendFromArray", "cbForCondition", __VfpStr(VFPErrors.VFP_FOR_CONDITION_MUST_BE_LOGIC), 3, {uResult})
                ENDIF
                IF !uResult
                    LOOP
                ENDIF
            ENDIF
            keep := TRUE
            accepted++
            IF buffer != NULL .AND. row < count
                IF buffer:BufferMode == 1
                    _DbThrowErrorOnFailure("DbAppendFromArray", buffer:PrepareBufferedWrite())
                ELSE
                    SqlInsertWriter.FinishBatchRow(target, FALSE)
                ENDIF
            ENDIF
        CATCH
            IF buffer != NULL
                _TALLY := accepted
            ENDIF
            THROW
        FINALLY
            IF !keep
                IF buffer != NULL
                    buffer:RevertRows(FALSE)
                ELSE
                    DbBuffRefresh()
                ENDIF
            ENDIF
        END TRY
    NEXT
    _TALLY := accepted
    RETURN TRUE

STATIC FUNCTION __ImportValue(target AS RddFieldInfo, value AS OBJECT, source AS RddFieldInfo) AS OBJECT
    IF value == NULL .OR. value == DBNull.Value .OR. target:FieldType == source:FieldType
        RETURN value
    ENDIF
    IF source:FieldType == DbFieldType.Character .OR. source:FieldType == DbFieldType.VarChar .OR. ;
            source:FieldType == DbFieldType.Memo
        // A memo mapped to a numeric column assigns zero, even when it contains digits.
        VAR text := IIF(source:FieldType == DbFieldType.Memo, "", (STRING)value)
        VAR number := VfpImport.ParseNumber(text, target:FieldType, FALSE)
        IF number != NULL
            RETURN number
        ENDIF
    ENDIF
    RETURN __ConvertImportValue(target, SqlValue.FromField(value), source)

STATIC FUNCTION __ConvertImportValue(target AS RddFieldInfo, value AS USUAL, source AS RddFieldInfo) AS OBJECT
    IF target:FieldType == DbFieldType.Integer
        IF value:IsNumeric
            RETURN SqlAssignmentConversion.SingleValue(target, value)
        ENDIF
        IF IsString(value)
            RETURN (INT)Math.Truncate((REAL8)Val((STRING)value))
        ENDIF
    ELSEIF target:FieldType == DbFieldType.Character
        IF value:IsLogic
            RETURN IIF((LOGIC)value, "T", "F")
        ENDIF
        IF source == NULL .AND. value:IsNumeric
            RETURN VfpNumericText.Format(Math.Truncate((REAL8)value), target:Length, 0)
        ENDIF
    ENDIF
    RETURN SqlAssignmentConversion.BatchValue(target, value, source)

STATIC FUNCTION __PrepareAppendFrom() AS IVfpBufferedDml
    // Validate the previous edit before opening a file or evaluating FOR.
    IF RuntimeState.Dialect == XSharpDialect.FoxPro .AND. RuntimeState.Workareas:CurrentWorkarea IS IVfpBufferedDml VAR buffer
        IF buffer:BufferMode > 1
            _DbThrowErrorOnFailure("APPEND FROM", buffer:PrepareBufferedWrite())
        ENDIF
        RETURN buffer
    ENDIF
    RETURN NULL

/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/dbapp/*" />
[NeedsAccessToLocals(FALSE)];
FUNCTION DbAppFox(cSourceFile, cType, aFields, cbForCondition, cbWhileCondition, nNext,nRecord, lRest, cSheet, nCodePage, lNoOptimize) AS USUAL CLIPPER
    local cInPutType as STRING
    LOCAL result as LOGIC
    cInPutType := cType
    var cDelim := RuntimeState.DelimRDD
    RuntimeState.Tally := _TALLY
    TRY
        VAR buffer := __PrepareAppendFrom()
        VAR format := cInPutType:ToLower()
        IF buffer != NULL .AND. (format == "dbf" .OR. format == "csv") .AND. !IsNil(cbForCondition)
            // VFP checks FOR against the current destination before opening the input.
            VAR condition := (OBJECT)cbForCondition ASTYPE ICodeblock
            IF condition != NULL
                _DbThrowErrorOnFailure(__FUNCTION__, DbTransInfo.TestImportFilter(RuntimeState.Workareas:CurrentWorkarea, condition, OUT VAR _))
            ENDIF
        ENDIF
        SWITCH format
        CASE "dbf"
            LOCAL convertValue := NULL AS Func<RddFieldInfo, OBJECT, RddFieldInfo, OBJECT>
            IF buffer != NULL
                convertValue := { target, value, source => __ImportValue(target, value, source) }
            ENDIF
            result := __DbApp(cSourceFile, aFields, cbForCondition, cbWhileCondition, nNext, nRecord, lRest, NIL, NIL, convertValue)
        CASE "csv"
            RuntimeState.DelimRDD := "CSV"
            if String.IsNullOrEmpty(System.IO.Path.GetExtension(cSourceFile))
                cSourceFile += ".csv"
            endif
            result := DbAppDelim(cSourceFile, ",", aFields, cbForCondition, cbWhileCondition, nNext, nRecord, lRest)
        CASE "sdf"
            if String.IsNullOrEmpty(System.IO.Path.GetExtension(cSourceFile))
                cSourceFile += ".txt"
            endif
            result := DbAppSdf(cSourceFile, aFields, cbForCondition, cbWhileCondition, nNext,nRecord, lRest)
        CASE "foxplus"
        CASE "fox2x"
            result := DbApp(cSourceFile, aFields, cbForCondition, cbWhileCondition, nNext,nRecord, lRest,"DBFCDX")
        OTHERWISE
            // Other Formats
            // DIF,MOD,SYLK,WK1,WKS,WR1,WRK,XLS,XL5, XL8
            Throw NotSupportedException{__VfpStr(VFPErrors.VFP_INVALID_FORMAT, "input", cInPutType)}
        END SWITCH
    FINALLY
        RuntimeState.DelimRDD := cDelim
        _TALLY := RuntimeState.Tally
    END TRY
    return result
/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/dbappdelim/*" />
[NeedsAccessToLocals(FALSE)];
FUNCTION DbAppDelimFox (cTargetFile, cDelim, cChar, aFields, cbForCondition, cbWhileCondition, nNext,nRecord, lRest, nCodePage, lNoOptimize)   AS LOGIC CLIPPER
    IF IsString(cDelim)
        VAR sDelim := Upper(cDelim)
        if sDelim == "\TAB"
            cDelim := e"\t"
        elseif sDelim == "\BLANK"
            cDelim := " "
        endif
    ENDIF
    if !IsString(cChar)
        cChar := e"\""
    ENDIF
    RuntimeState.StringDelimiter := cChar
    RuntimeState.Tally := _TALLY
    TRY
        __PrepareAppendFrom()
        RETURN DbAppDelim(cTargetFile, cDelim, aFields, cbForCondition, cbWhileCondition, nNext,nRecord, lRest)
    FINALLY
        _TALLY := RuntimeState.Tally
    END TRY

/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/dbsort/*" />
FUNCTION DbSortFox(cTargetFile, acFields, cbForCondition, cbWhileCondition, nNext, nRecord, ;
        lRest, lNoOpt, lDesc, acOutPutFields)   AS LOGIC CLIPPER
    // acFields = the list of fields to sort on
    // acOutPutFields = the list of fields to write
    acOutPutFields := __BuildFieldList(acOutPutFields, TRUE)
    RETURN DbSort(cTargetFile, acFields, cbForCondition, cbWhileCondition, nNext, nRecord, ;
        lRest, lNoOpt, lDesc, acOutPutFields)


    // function that handles extra options for the FoxPro variant of the USE command
    // Several options are relevant for remote views in the Database only:
    // - Online
    // - Admin
    // - NoRequery
    // - NoData
    // - ConnString

/// <exclude />
FUNCTION __VfpUseArea(uArea, cDataFile, cAlias, lShared, lReadOnly, ;
        lOnline, lAdmin, lAgain, lNoData, lNoRequery, nDataSession, uConnection, cbIndexes, cbOrder) AS LOGIC CLIPPER
    // Older compiled USE commands apply ORDER themselves after DbUseAreaFox returns.
    VAR previous := RuntimeState.Workareas:CurrentWorkareaNO
    TRY
        VAR opened := DbUseAreaFox(_Args())
        IF opened .AND. !IsNil(cbOrder)
            Eval(cbOrder)
        ENDIF
        RETURN opened
    FINALLY
        IF !IsNil(uArea)
            RuntimeState.Workareas:CurrentWorkareaNO := previous
        ENDIF
    END TRY

/// <include file="VFPRuntimeDocs.xml" path="Runtimefunctions/dbuseareafox/*" />
FUNCTION DbUseAreaFox(uArea, cDataFile, cAlias, lShared, lReadOnly, ;
        lOnline, lAdmin, lAgain, lNoData, lNoRequery, nDataSession, uConnection, cbIndexes) AS LOGIC CLIPPER

    LOCAL source := NULL AS Workarea
    VAR previous := RuntimeState.Workareas:CurrentWorkareaNO
    IF !IsNil(uArea)
        DbSelectArea(uArea)
    ENDIF
    IF !IsNil(lAgain) .and. lAgain
        var ext := System.IO.Path.GetExtension(cDataFile)
        if String.IsNullOrEmpty(ext)
            cDataFile := System.IO.Path.ChangeExtension(cDataFile, ".dbf")
        endif
        if File(cDataFile)
            cDataFile := FPathName()
        endif
        IF DbTableFileSwap.FindOpenTable(cDataFile) IS Workarea VAR wa
            IF wa:Exclusive
                source := wa
            ELSE
                lShared := wa:Shared
                IF wa:ReadOnly
                    lReadOnly := TRUE
                ENDIF
            ENDIF
        ENDIF
    ENDIF
    if IsNil(cAlias)
        cAlias := System.IO.Path.GetFileNameWithoutExtension( cDataFile ):ToUpper()
        if VoDbGetSelect(cAlias) > 0
            cAlias := Chr(64+RuntimeState.DataSession:CurrentWorkareaNO)
            DO WHILE VoDbGetSelect(cAlias) > 0
                cAlias := Chr(Asc(cAlias)+1)
            ENDDO
        ENDIF

    ENDIF
    VAR indexes := (OBJECT)cbIndexes ASTYPE CODEBLOCK[]
    IF source != NULL
        // Only the original RDD can attach another area to an exclusive table.
        LOCAL opened := FALSE AS LOGIC
        TRY
            IF IsNil(lReadOnly) .OR. !lReadOnly
                RuntimeState.LastRddError := Error{"Opening an exclusive table AGAIN requires NOUPDATE."}
            ELSEIF indexes != NULL .AND. source:Info(DBI_CURSORSTORAGE, ;
                System.Array.ConvertAll<CODEBLOCK, STRING>(indexes, {cb => (STRING)Eval(cb)})) == NULL
                RuntimeState.LastRddError := Error{"USE AGAIN requires the open independent indexes in the same order."}
            ELSE
                opened := CoreDb.UseCursorAgain(FALSE, source, cAlias)
            ENDIF
            IF !opened
                RuntimeState.LastRddError ??= Error{"Could not open exclusive table AGAIN: " + source:Alias}
                RETURN _DbThrowErrorOnFailure(__FUNCTION__, FALSE)
            ENDIF
            RETURN TRUE
        FINALLY
            IF !opened
                RuntimeState.Workareas:CurrentWorkareaNO := previous
            ENDIF
        END TRY
    ENDIF
    VAR result := DbUseArea(FALSE, NIL, cDataFile, cAlias, lShared, lReadOnly)
    // Each INDEX expression can depend on the previously opened indexes.
    IF result .AND. indexes != NULL
        FOREACH VAR cb IN indexes
            DbSetIndex(Eval(cb))
        NEXT
    ENDIF
    RETURN result

/// <include file="VFPDocs.xml" path="Runtimefunctions/seek/*" />
FUNCTION DbSeekFox(uExpr, uOrder, cBagName, lDescend) AS LOGIC CLIPPER
    RETURN _SeekInOrder(uExpr, uOrder, cBagName, lDescend, NULL, FALSE, FALSE)

INTERNAL FUNCTION _NoSeekOrderError() AS Error
    RETURN DbTransactionManager.CreateError(26u, "Table has no index order set.")

STATIC FUNCTION __ProbeOrder(key AS USUAL, probe AS IVfpBufferedDml, keyMatch AS LOGIC, move AS LOGIC) AS LOGIC
    RETURN _DbThrowErrorOnFailure(IIF(keyMatch, "KEYMATCH", "INDEXSEEK"), ;
        probe:ProbeIndex({ => DbSeek(key) }, keyMatch, move, OUT VAR hit)) .AND. hit

INTERNAL FUNCTION _SeekInOrder(key AS USUAL, uOrder AS USUAL, cBagName AS USUAL, lDescend AS USUAL, ;
        probe AS IVfpBufferedDml, keyMatch AS LOGIC, move AS LOGIC) AS LOGIC
    VAR rdd := RuntimeState.DataSession:CurrentWorkarea
    VAR fox := IIF(RuntimeState.Dialect == XSharpDialect.FoxPro, rdd ASTYPE IVfpBufferedDml, NULL)
    IF IsNil(uOrder) .AND. IsNil(cBagName)
        IF fox != NULL .AND. !fox:HasCurrentOrder
            THROW _NoSeekOrderError()
        ENDIF
        RETURN IIF(probe == NULL, DbSeek(key,,lDescend), __ProbeOrder(key, probe, keyMatch, move))
    ENDIF
    IF fox != NULL
        IF IsNumeric(uOrder)
            VAR number := (INT)Math.Truncate((REAL8)uOrder)
            IF keyMatch .AND. number < 1
                THROW _BufferArgumentError()
            ENDIF
            uOrder := Math.Max(1, number)
        ELSEIF keyMatch .OR. (!IsString(uOrder) .AND. !IsNil(uOrder))
            THROW _BufferArgumentError()
        ELSEIF IsString(uOrder) .AND. String.IsNullOrEmpty((STRING)uOrder)
            THROW DbTransactionManager.CreateError(1683u, "Index tag is not found.")
        ENDIF
    ENDIF
    VAR reader := rdd ASTYPE IVfpOrderRead
    USING VAR orderLease := reader?:BeginOrderRead()
    IF reader != NULL
        IF orderLease == NULL
            THROW RuntimeState.LastRddError
        ENDIF
        IF IsString(uOrder) .AND. (IsNil(cBagName) .OR. IsString(cBagName)) .AND. ;
                reader:IsCurrentTag((STRING)uOrder, IIF(IsNil(cBagName), "", (STRING)cBagName))
            RETURN IIF(probe == NULL, DbSeek(key,,lDescend), __ProbeOrder(key, probe, keyMatch, move))
        ENDIF
    ENDIF
    VAR currentOrder := OrdName()
    VAR bagName := OrdBagName()
    TRY
        IF fox == NULL
            OrdSetFocus(uOrder, cBagName)
        ELSEIF !DbSetOrder(uOrder, cBagName)
            IF RuntimeState.LastRddError != NULL
                THROW RuntimeState.LastRddError
            ENDIF
            IF keyMatch
                THROW _NoSeekOrderError()
            ENDIF
            THROW DbTransactionManager.CreateError(1683u, "Index tag is not found.")
        ENDIF
        RETURN IIF(probe == NULL, DbSeek(key,,lDescend), __ProbeOrder(key, probe, keyMatch, move))
    FINALLY
        IF IsString(currentOrder) .AND. String.IsNullOrEmpty((STRING) currentOrder)
            OrdSetFocus(0)
        ELSE
            OrdSetFocus(currentOrder, bagName)
        ENDIF
    END TRY

/// <include file="VFPDocs.xml" path="Runtimefunctions/seek/*" />
[FoxProFunction("SEEK", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION Seek(uExpression, uWorkarea, uOrder) AS LOGIC CLIPPER
    LOCAL dwCurrentWorkarea := 0 AS DWORD
    IF RuntimeState.Dialect == XSharpDialect.FoxPro
        dwCurrentWorkarea := RuntimeState.CurrentWorkarea
        RuntimeState.CurrentWorkarea := _BufferArea(uWorkarea, FALSE, TRUE)
    ELSEIF !IsNil(uWorkarea)
        dwCurrentWorkarea := VoDbGetSelect()
        IF ! DbSelectArea( uWorkarea )
            RETURN FALSE
        ENDIF
    ENDIF
    TRY
        RETURN DbSeekFox(uExpression, uOrder)
    FINALLY
        IF dwCurrentWorkarea != 0
            DbSelectArea( dwCurrentWorkarea )
        ENDIF
    END TRY

/// <include file="VFPDocs.xml" path="Runtimefunctions/txnlevel/*" />
[FoxProFunction("TXNLEVEL", FoxFunctionCategory.Database, FoxEngine.SQL, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION TxnLevel( ) AS LONG
    RETURN DbTransactionManager.CurrentLevel

/// <exclude />
FUNCTION __VfpBeginTransaction() AS VOID
    DbTransactionManager.BeginTransaction()
    RETURN

/// <exclude />
FUNCTION __VfpEndTransaction() AS VOID
    DbTransactionManager.EndTransaction()
    RETURN

/// <exclude />
FUNCTION __VfpRollback() AS VOID
    DbTransactionManager.Rollback()
    RETURN

INTERNAL FUNCTION _ResolveTransactionArea(uArea AS USUAL, cFunction AS STRING) AS DWORD
    IF IsNil(uArea)
        RETURN RuntimeState.CurrentWorkarea
    ELSEIF IsNumeric(uArea)
        RETURN (DWORD) uArea
    ELSEIF IsString(uArea)
        VAR cAlias := ((STRING) uArea):Trim()
        VAR nArea := RuntimeState.Workareas:FindAlias(cAlias)
        IF nArea == 0
            THROW DbTransactionManager.CreateError(13u, "Alias '" + cAlias:ToUpperInvariant() + "' is not found.")
        ENDIF
        RETURN nArea
    ENDIF
    THROW Error.ArgumentError(cFunction, nameof(uArea), 1, {uArea})

/// <include file="VFPDocs.xml" path="Runtimefunctions/istransactable/*" />
[FoxProFunction("ISTRANSACTABLE", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION IsTransactable( uArea := NIL AS USUAL ) AS LOGIC
    VAR nArea := _ResolveTransactionArea(uArea, __FUNCTION__)
    VAR oRdd := RuntimeState.Workareas:GetRDD(nArea)
    IF oRdd == NULL_OBJECT
        RETURN FALSE
    ENDIF
    RETURN DbTransactionManager.IsRddTransactable(oRdd)

/// <include file="VFPDocs.xml" path="Runtimefunctions/maketransactable/*" />
[FoxProFunction("MAKETRANSACTABLE", FoxFunctionCategory.Database, FoxEngine.WorkArea, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION MakeTransactable( uArea := NIL AS USUAL ) AS LOGIC
    VAR nArea := _ResolveTransactionArea(uArea, __FUNCTION__)
    VAR oRdd := RuntimeState.Workareas:GetRDD(nArea)
    IF oRdd == NULL_OBJECT
        RETURN TRUE
    ENDIF
    IF oRdd IS IDbTransactableRdd VAR target
        FOREACH VAR number IN RuntimeState.Workareas:OpenAliases:Values
            VAR other := RuntimeState.Workareas:GetRDD(number)
            IF other IS IVfpBuffering VAR buffer .AND. buffer:BufferMode >= 4 .AND. ;
                    other IS IDbTransactableRdd VAR tx .AND. String.Equals(target:FullPath, tx:FullPath, StringComparison.OrdinalIgnoreCase)
                THROW DbTransactionManager.CreateError(1579u, "Command cannot be issued on a table with cursors in table buffering mode.")
            ENDIF
        NEXT
    ENDIF
    RETURN DbTransactionManager.MakeRddTransactable(oRdd)

/// <include file="VFPDocs.xml" path="Runtimefunctions/ismemofetched/*" />
[FoxProFunction("ISMEMOFETCHED", FoxFunctionCategory.SQL, FoxEngine.SQL, FoxFunctionStatus.Partial, FoxCriticality.Medium)];
FUNCTION IsMemoFetched( uField AS USUAL, uArea := NIL AS USUAL) AS USUAL
    IF !XSharp.RT.Functions.Used()
        RETURN FALSE
    ENDIF
    IF XSharp.RT.Functions.Bof() .or. XSharp.RT.Functions.Eof()
        RETURN DBNull.Value
    ENDIF
    RETURN TRUE


/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/dbcopystruct/*" />
FUNCTION DbCopyStructFox(cTargetFile, aFields, lCdx) AS LOGIC CLIPPER
    LOCAL acStruct AS ARRAY
    IF IsArray(aFields)
        acStruct := aFields
    ELSE
        acStruct := NULL_ARRAY
    ENDIF
    VAR siFrom := VoDbGetSelect()
    TRY
        VAR result := DbCreate(cTargetFile, VoDb.FieldList(DbStruct(), acStruct, NULL_ARRAY) )
        IF result .AND. IsLogic(lCdx) .AND. lCdx
            VAR aOrders := __DbGetTags()
            result := DbUseArea(TRUE, ,cTargetFile,__UniqueAlias(cTargetFile),FALSE,FALSE)
            IF result
                TRY
                    result := __DbCreateTags(aOrders)
                FINALLY
                    VoDbCloseArea()
                END TRY
            ENDIF
        ENDIF
        RETURN result
    FINALLY
        VoDbSetSelect((INT) siFrom)
    END TRY

/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/dbcopyxstruct/*" />
FUNCTION DbCopyXStructFox(cTargetFile AS STRING) AS LOGIC
    return DbCopyXStruct(cTargetFile)

/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/dblocate/*" />
/// <seealso cref="NeedsAccessToLocalsAttribute" />
[NeedsAccessToLocals(FALSE)];
FUNCTION DbLocate(cbForCondition, cbWhileCondition, nNext, nRecord, lRest, lNoOpt ) AS LOGIC CLIPPER
    RETURN XSharp.RT.Functions.DbLocate(_Args())

/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/dbeval/*" />
/// <seealso cref="NeedsAccessToLocalsAttribute" />
[NeedsAccessToLocals(FALSE)];
FUNCTION DbEval(cbExecute, cbForCondition, cbWhileCondition, nNext, nRecord, lRest, lNoOpt) AS LOGIC CLIPPER
    RETURN XSharp.RT.Functions.DbEval(_Args())

/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/dbtotal/*" />
/// <seealso cref="NeedsAccessToLocalsAttribute" />
[NeedsAccessToLocals(FALSE)];
FUNCTION DbTotal(cTargetFile, cbKey, acFields,  cbForCondition, cbWhileCondition, ;
        nNext, nRecord, lRest, lNoOpt ) 	AS LOGIC CLIPPER
    RETURN XSharp.RT.Functions.DbTotal(_Args())


/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/dbsetordercondition/*" />
/// <seealso cref="NeedsAccessToLocalsAttribute" />
[NeedsAccessToLocals(FALSE)];
FUNCTION DbSetOrderCondition(  cForCondition, cbForCondition, lAll, cbWhileCondition, ;
cbEval, nInterval, nStart, nNext, nRecord, lRest, lDescend, lAdditive, lCurrent, lCustom, ;
    lNoOptimize,lBinary,cCollation,lCandidate, lCompact) AS LOGIC CLIPPER
    RETURN XSharp.RT.Functions.DbSetOrderCondition(_Args())


/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/ordcondset/*" />
/// <seealso cref="NeedsAccessToLocalsAttribute" />
[NeedsAccessToLocals(FALSE)];
FUNCTION OrdCondSet(cForCondition, cbForCondition, lAll, cbWhileCondition, cbEval, nInterval, nStart,     ;
                    nNext, nRecord,lRest,lDescend,lAdditive,lCurrent, lCustom, lNoOptimize,;
                        lBinary,cCollation,lCandidate, lCompact     ) AS LOGIC CLIPPER
    RETURN XSharp.RT.Functions.DbSetOrderCondition(_Args())


/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/dbtrans/*" />
/// <seealso cref="NeedsAccessToLocalsAttribute" />
[NeedsAccessToLocals(FALSE)];
FUNCTION DbTrans(wTarget, aStruct, cbForCondition, cbWhileCondition, nNext, nRecord, lRest) AS LOGIC CLIPPER
    RETURN XSharp.RT.Functions.DbTrans(_Args())


/// <include file="VoFunctionDocs.xml" path="Runtimefunctions/dbjoin/*" />
/// <seealso cref="NeedsAccessToLocalsAttribute" />
[NeedsAccessToLocals(FALSE)];
FUNCTION DbJoin(cAlias, cTargetFile, acFields, cbForCondition, lNoOpt) AS LOGIC CLIPPER
    RETURN XSharp.RT.Functions.DbJoin(_Args())
