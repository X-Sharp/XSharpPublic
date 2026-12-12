//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

// See FoxProCmd.xh for the UDCs that are used to call these functions

USING System.Collections.Generic
USING System.Diagnostics
USING System.Reflection
USING XSharp.RDD.Support
USING XSharp.Internal



INTERNAL FUNCTION __GetFieldValues(aFieldList IN USUAL, lIncludeMemo AS LOGIC, lBlank AS LOGIC) AS NameValuePair[]
    var fields :=  __BuildFieldList(aFieldList, lIncludeMemo)
    var values := List<NameValuePair>{}
    FOREACH var cName in fields
        VAR uValue := __FieldGet(cName)
        if lBlank
            // VFP: a blank Character field keeps the size of the field
            LOCAL cType := NIL AS USUAL
            VoDb.FieldInfo(DBS_TYPE, (DWORD) FieldPos(cName), REF cType)
            IF IsString(uValue) .AND. IsString(cType) .AND. (STRING) cType == "C"
                uValue := Space(SLen(uValue))
            ELSE
                uValue := EmptyUsual(UsualType(uValue))
            ENDIF
        endif
        values:Add( NameValuePair{cName, uValue})
    NEXT
    RETURN values:ToArray()

INTERNAL FUNCTION __GetAllElements(cSource as STRING) AS STRING[]
    cSource := cSource:ToUpperInvariant()
    RETURN cSource:Split(<Char>{c' ',c',',c'\t'}, StringSplitOptions.RemoveEmptyEntries)

INTERNAL FUNCTION __BuildFieldList(aFieldList IN USUAL, lIncludeMemo as LOGIC) AS IList<String>
    VAR selected := List<string>{}
    IF IsArray(aFieldList)
        var aFlds := (ARRAY) aFieldList
        // FIELDS LIKE / EXCEPT without MEMO after it: build the list again with the memo fields
        IF lIncludeMemo .AND. aFlds IS XSharp.VFP.FieldWildArray VAR oWild
            RETURN __DbFieldListHelper({}, oWild:Included, oWild:Excluded, TRUE)
        ENDIF
        IF aFlds:Length > 0
            FOREACH cFld AS STRING in aFieldList
                selected:Add(cFld:ToString())
            NEXT
            RETURN selected
        ENDIF
    ENDIF
    LOCAL ffCount as DWORD
    ffCount := FCount()
    FOR VAR nFld := 1u to ffCount
        LOCAL lInclude AS LOGIC
        LOCAL cType := NIL as USUAL
        VoDb.FieldInfo(DBS_TYPE, nFld,REF cType)
        SWITCH (STRING) cType
        CASE "M"
        CASE "G"
            lInclude := lIncludeMemo
        OTHERWISE
            lInclude := TRUE
        END SWITCH
        IF lInclude
            LOCAL oVar := NULL AS OBJECT
            VoDb.FieldInfo( DBS_STRUCT, nFld, REF oVar)
            VAR oFld := (RddFieldInfo) oVar
            IF oFld:Alias != NULL
                selected:Add(oFld:Alias:ToUpperInvariant())
            ELSE
                selected:Add(oFld:Name:ToUpperInvariant())
            ENDIF
        ENDIF
    NEXT
    return selected




FUNCTION __ScatterMemVar(aFieldList, lBlank,lMemo) AS LOGIC CLIPPER
    EnforceType(REF lBlank, __UsualType.Logic)
    EnforceType(REF lMemo, __UsualType.Logic)

    VAR aFields := __GetFieldValues(aFieldList, lMemo, lBlank)
    FOREACH var oField in aFields
        __MemVarDecl(oField:Name, TRUE)
        __MemVarPut(oField:Name, oField:Value)
    NEXT
    RETURN TRUE

FUNCTION __GatherMemVar(aFieldList, lMemo) AS LOGIC CLIPPER
    VAR aFields := __BuildFieldList(aFieldList, lMemo)
    FOREACH var cField in aFields
        __FieldSet(cField, MemVarGet(cField))
    NEXT
    RETURN TRUE
#pragma options ("az", on)


[FoxArrayInputParameter(1)];
FUNCTION __ScatterArray(uSource, aFieldList, lBlank, lMemo) AS __FoxArray CLIPPER
    EnforceType(REF lBlank, __UsualType.Logic)
    EnforceType(REF lMemo, __UsualType.Logic)
    VAR aFields := __GetFieldValues(aFieldList, lMemo, lBlank)
    VAR nLen    := (DWORD) aFields:Length

    LOCAL aResult AS __FoxArray
    LOCAL aSource := NULL_ARRAY as ARRAY
    IF IsArray(uSource)
        aSource := uSource
        if aSource IS __FoxArray VAR aFox
            nLen := Min(ALen(aFox, 0), nLen)
            aResult := aFox
        ELSE
            nLen := Min(ALen(aSource), nLen)
            // Convert aSource to a FoxArray
            aResult := __FoxArray{aSource}
        ENDIF

    ELSE
        aResult := __FoxArray{(DWORD) nLen}
    ENDIF
    IF nLen > 0
        FOR VAR nI := 0 to nLen-1
            VAR oField := aFields[nI]
            aResult[nI] := oField:Value
        NEXT
    ENDIF
    RETURN aResult


FUNCTION __GatherArray(uSource, aFieldList, lMemo) AS LOGIC CLIPPER
    VAR aFields := __BuildFieldList(aFieldList, lMemo)
    VAR current := 0
    IF ! IsArray(uSource)
        RETURN FALSE
    ENDIF
    LOCAL aSource := uSource as ARRAY
    var found    := FALSE
    FOREACH var cField in aFields
        if aSource:Length > current
            __FieldSet(cField, aSource[current++])
            found    := TRUE

        endif
    NEXT
    RETURN found

#pragma options ("az", default)

    [NeedsAccessToLocals(FALSE)];
FUNCTION __ScatterObject(aFieldList, lBlank, cObject, lAdditive, lMemo) AS OBJECT CLIPPER
    LOCAL oResult := NULL_OBJECT as OBJECT
    EnforceType(REF lBlank, __UsualType.Logic)
    EnforceType(REF lBlank, __UsualType.Logic)
    EnforceType(REF lMemo, __UsualType.Logic)
    // __GetFieldValues applies the field list (FIELDS clause)
    VAR aFields := __GetFieldValues(aFieldList, lMemo, lBlank)
    IF !IsLogic(lAdditive)
        lAdditive := FALSE
    ENDIF
    IF IsString(cObject) .and. lAdditive
        TRY
            LOCAL uObject := VarGet(cObject) AS USUAL
            IF IsObject(uObject)
                oResult := uObject
            ENDIF
        CATCH
            oResult := NULL_OBJECT
        END TRY
    ENDIF
    IF oResult == NULL_OBJECT
        oResult := XSharp.VFP.Empty{}
    ENDIF
    IF oResult IS XSharp.VFP.Empty VAR oEmpty
        FOREACH var oField in aFields
            oEmpty:_AddProperty(oField:Name, oField:Value)
        NEXT
    ELSE
        FOREACH var oField in aFields
            AddProperty(oResult, oField:Name, oField:Value)
        NEXT
    ENDIF
    RETURN oResult


FUNCTION __GatherObject(oObject, aFieldList, lMemo ) AS LOGIC CLIPPER
    VAR aFields := __BuildFieldList(aFieldList, lMemo)
    LOCAL oLocal as OBJECT
    IF ! IsObject(oObject)
        RETURN FALSE
    ENDIF
    oLocal := oObject
    IF oLocal IS XSharp.IDynamicProperties VAR oDynamic
        var props := List<String>{}
        props:AddRange(oDynamic:GetPropertyNames())
        FOREACH var cField in aFields
            if props:IndexOf(cField:ToUpper()) >= 0
                var value := oDynamic:NoIvarGet(cField)
                __FieldSet(cField, value)
            endif
        NEXT
    ELSE
        FOREACH var cField in aFields
            var value := IVarGet(oLocal, cField)
            __FieldSet(cField, value)
        NEXT
    ENDIF
    RETURN TRUE




