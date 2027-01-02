//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
// functions used by the compiler

USING XSharp.Internal
USING System.Collections
USING System.Reflection
/// <exclude />
FUNCTION __StringCompare(strLHS AS STRING, strRHS AS STRING) AS INT
    RETURN RuntimeState.StringCompare(strLHS, strRHS)


/// <exclude />
FUNCTION  __StringEquals(strLHS AS STRING, strRHS AS STRING) AS LOGIC
    LOCAL IsEqual:= FALSE AS LOGIC
    LOCAL lengthRHS AS INT
    IF Object.ReferenceEquals(strLHS, strRHS)
        IsEqual := TRUE
    ELSEIF RuntimeState.Exact
        IF RuntimeState.Dialect == XSharpDialect.FoxPro
            // VFP pads the shorter string with blanks, so "L3 " = "L3" is TRUE with SET EXACT ON
            IsEqual := ExactStringHelpers.EqualsIgnoringTrailingBlanks(strLHS, strRHS)
        ELSE
            IsEqual := String.Equals(strLHS , strRHS)
        ENDIF
    ELSEIF strLHS != NULL .AND. strRHS != NULL
        lengthRHS := strRHS:Length
        IF lengthRHS == 0
            IsEqual := TRUE        // With SetExact(FALSE) then "aaa" = "" returns TRUE
        ELSEIF lengthRHS <= strLHS:Length

            IsEqual := String.Compare( strLHS, 0, strRHS, 0, lengthRHS, StringComparison.Ordinal ) == 0
        ENDIF
    ELSEIF strLHS == NULL .AND. strRHS == NULL
        IsEqual := TRUE
    ENDIF
    RETURN IsEqual

/// <exclude />
FUNCTION  __StringNotEquals(strLHS AS STRING, strRHS AS STRING) AS LOGIC
    LOCAL notEquals := FALSE AS LOGIC
    LOCAL lengthRHS AS INT
    IF Object.ReferenceEquals(strLHS, strRHS)
        notEquals := FALSE
    ELSEIF RuntimeState.Exact
        IF RuntimeState.Dialect == XSharpDialect.FoxPro
            notEquals := !ExactStringHelpers.EqualsIgnoringTrailingBlanks(strLHS, strRHS)
        ELSE
            notEquals := !String.Equals(strLHS , strRHS)
        ENDIF
    ELSEIF strLHS != NULL .AND. strRHS != NULL
        // shortcut: chec first char
        lengthRHS := strRHS:Length
        IF lengthRHS == 0
            notEquals := FALSE        // With SetExact(FALSE) then "aaa" = "" returns TRUE
        ELSEIF lengthRHS <= strLHS:Length
            notEquals := String.Compare( strLHS, 0, strRHS, 0, lengthRHS, StringComparison.Ordinal ) != 0
        ELSE
            notEquals := TRUE
        ENDIF
    ELSEIF strLHS == NULL .AND. strRHS == NULL
        notEquals := FALSE
    ELSE
        notEquals := TRUE
    ENDIF
    RETURN notEquals

/// <exclude />
FUNCTION __FieldGet( fieldName AS STRING ) AS USUAL
    LOCAL fieldpos := FieldPos( fieldName ) AS DWORD
    IF fieldpos == 0
        THROW Error.VoDbError( EG_ARG, EDB_FIELDNAME, __FUNCTION__,  NAMEOF(fieldName), 1, <OBJECT>{fieldName}  )
    ENDIF
    RETURN __ReadField(fieldpos, __FUNCTION__)

/// <exclude />
FUNCTION __TryGetField(fieldName AS STRING, value OUT USUAL) AS LOGIC
    // FieldPos clears LastRddError even when the name resolves to a local.
    VAR rdd := RuntimeState.DataSession:CurrentWorkarea
    VAR fieldpos := IIF(rdd == NULL, 0, rdd:FieldIndex(fieldName))
    IF fieldpos <= 0
        value := NIL
        RETURN FALSE
    ENDIF
    value := __ReadField((DWORD)fieldpos, __FUNCTION__)
    RETURN TRUE

STATIC FUNCTION __ReadField(fieldpos AS DWORD, caller AS STRING) AS USUAL
    LOCAL ret := NULL AS OBJECT
    _DbThrowErrorOnFailure(caller, CoreDb.FieldGet(fieldpos, REF ret))
    IF ret == NULL
        CoreDb.FieldInfo(DBS_BLANK, fieldpos, REF ret)
    ENDIF
    RETURN ret


/// <exclude />
FUNCTION __FieldGetWa( area AS USUAL, fieldName AS STRING ) AS USUAL
    // XBase defines that 'M' in 'M->Name' means a Memvar
    IF area:IsNil
        RETURN __FieldGet(fieldName)
    ENDIF
    IF area:IsString .AND. ((STRING) area):ToUpper() == "M"
        RETURN __MemVarGet(fieldName)
    ENDIF
    IF area:IsSymbol .AND. ((STRING) area):ToUpper() == "M"
        RETURN __MemVarGet(fieldName)
    ENDIF
    RETURN FieldGetSelect(area,fieldName)

 INTERNAL FUNCTION IsMemberAccessible(mem as MemberInfo, isSelf as LOGIC, lAssembly as LOGIC) AS LOGIC
    local nFrame := 0 as long
    var memType  := mem:DeclaringType
    // find first frame that is not in our runtime
    var st := System.Diagnostics.StackTrace{FALSE}
    for var i := 0 to st:FrameCount - 1
        var frame := st:GetFrame(i)
        var m := frame:GetMethod()
        if !m:DeclaringType:Assembly:FullName:StartsWith("XSharp.")
            nFrame := i
            exit
        endif
    next
    if nFrame == 0
        return false
    endif
    var callingFrame := st:GetFrame(nFrame)
    var type := callingFrame:GetMethod():DeclaringType
    if isSelf
        return type == memType
    elseif lAssembly
        return type:Assembly == memType:Assembly
    endif
    return memType:IsAssignableFrom(type)
/// <exclude />
[NeedsAccessToLocals(FALSE)];
FUNCTION __FieldGetWa2(wa AS STRING, fldName AS STRING, lAllowUndeclared AS LOGIC) AS USUAL
    LOCAL nArea := VoDbGetSelect(wa) AS DWORD
    LOCAL err := NULL as Error
    IF nArea != 0
        RETURN __FieldGetWa(wa, fldName)
    ENDIF
    IF XSharp.MemVar.LocalFind(wa, out var uLocal, out var _)
        return IVarGet(uLocal, fldName)
    ENDIF
    local ok as LOGIC
    local ex := NULL as Exception
    IF XSharp.MemVar.LocalFind("SELF", out uLocal, out var _)
        local oLocal := uLocal as object
        try
            var ivar := (OBJECT) IVarGet(oLocal, wa)
            // we do not use IVarGet because we also want to support static fields and properties
            var res := _GetValue(ivar:GetType(), ivar)
            if ok
                return res
            endif
            err := Error{EG_NOVAR, nameof(fldName), ErrString(EG_NOVAR) + ": " + fldName}
            err:FuncSym := __function__
            err:ArgNum := 2
            err:Args := <OBJECT>{wa, fldName}
            THROW err

        catch e as Exception
            ex := e
        end try
    ENDIF
    if (lAllowUndeclared)
        if XSharp.MemVar.TryGet(wa, out var value)
            return IVarGet(value, fldName)
        endif
    endif
    local type := OOPHelpers.FindClass(wa,false) as System.Type
    if type != null
        var res := _GetValue(type, null)
        if ok
            return res
        endif
        var oError :=  XSharp.Error.VOError( EG_NOVARMETHOD, __function__, nameof(fldName), 2, <object>{wa, fldName})
        oError:Description := oError:Message + i": '{fldName}'"
        throw oError
    endif
    IF Globals.Get(wa, OUT var uGlobal)
        return IVarGet(uGlobal, fldName)
    ENDIF
    if ex != null
        throw ex
    endif

    err := Error{EG_NOVAR, nameof(wa), ErrString(EG_NOVAR) + ": " + wa}
    err:FuncSym := __function__
    err:ArgNum := 2
    err:Args := <OBJECT>{wa, fldName}
    THROW err
    LOCAL FUNCTION _GetValue(oType as System.Type, oObject as object) as USUAL
        ok := TRUE
        if oObject is IDynamicProperties var oDynamic
            try
                return oDynamic:NoIvarGet(fldName)
            CATCH as Exception
                ok := FALSE
                RETURN NIL
            end try
        endif

        var mem := OOPHelpers.GetFieldOrProperty(oType, fldName)
        if mem is FieldInfo var fld
            if ! fld:IsPublic
                if ! IsMemberAccessible(fld, fld:IsPrivate, fld:IsFamilyOrAssembly)
                    ok := FALSE
                    return NIL
                endif
            endif
            return fld:GetValue(oObject)
        elseif mem is PropertyInfo var prop .and. prop:CanRead
            if ! prop:GetMethod:IsPublic
                if ! IsMemberAccessible(prop, prop:GetMethod:IsPrivate, prop:GetMethod:IsFamilyOrAssembly)
                    ok := FALSE
                    return NIL
                endif
            endif
            return prop:GetValue(oObject)
        endif
        ok := FALSE
        RETURN NIL
    END FUNCTION

/// <exclude />
FUNCTION __FieldSet( fieldName AS STRING, uValue AS USUAL ) AS USUAL
    LOCAL fieldpos := FieldPos( fieldName ) AS DWORD
    IF fieldpos == 0
        THROW Error.VoDbError( EG_ARG, EDB_FIELDNAME, __FUNCTION__,  NAMEOF(fieldName), 1, <OBJECT>{fieldName}  )
    ELSE
        _DbThrowErrorOnFailure(__FUNCTION__, CoreDb.FieldPut( fieldpos, uValue))
    ENDIF
    // We return the original value to allow chained expressions
    RETURN uValue


/// <exclude />
FUNCTION __FieldSetWa( area AS USUAL, fieldName AS STRING, uValue AS USUAL ) AS USUAL
    IF area:IsNil
        RETURN __FieldSet(fieldName,uValue)
    ENDIF
    IF area:IsString .AND. ((STRING) area):ToUpper() == "M"
        RETURN __MemVarPut(fieldName,uValue)
    ENDIF
    IF area:IsSymbol .AND. ((STRING) area):ToUpper() == "M"
        RETURN __MemVarPut(fieldName,uValue)
    ENDIF
    FieldPutSelect(area,fieldName,uValue)
    RETURN uValue


/// <exclude />
[NeedsAccessToLocals(FALSE)];
FUNCTION __FieldSetWa2(wa AS STRING, fldName AS STRING, uValue AS USUAL,lAllowUndeclared AS LOGIC) AS USUAL
    LOCAL nArea := VoDbGetSelect(wa) AS DWORD
    LOCAL err := NULL as Error
    IF nArea != 0
        LOCAL nOldArea := RuntimeState.CurrentWorkarea AS DWORD
        TRY
            IF nArea != nOldArea
                VoDbSetSelect((INT)nArea)
            ENDIF
            var isLocked := DbRecordInfo(DBRI_LOCKED)
            IF ! isLocked
                DbAutoLock()
            ENDIF
            var result := __FieldSet(fldName,uValue)
            IF ! isLocked
                DbAutoUnLock()
            ENDIF
            RETURN result
        Finally
            IF nArea != nOldArea
                VoDbSetSelect((INT)nOldArea)
            ENDIF
        END TRY

    ENDIF
    IF XSharp.MemVar.LocalFind(wa, out var uLocal, out var _)
        return IVarPut(uLocal, fldName, uValue)
    ENDIF
    IF XSharp.MemVar.LocalFind("SELF", out uLocal, out var _)
        local oLocal := uLocal as object
        // we do not use IVarPut because we also want to support static fields and properties
        try
            // if the field is not found, we will get an exception and we will continue to the next check
            var ivar := (OBJECT) IVarGet(oLocal, wa)
            IF _SetValue(ivar:GetType(), ivar, uValue)
                return uValue
            ENDIF
        catch as Exception
            nop
        end try

    ENDIF
    if (lAllowUndeclared)
        if XSharp.MemVar.TryGet(wa, out var value)
            return IVarPut(value, fldName, uValue)
        endif
    endif
    local type := OOPHelpers.FindClass(wa,false) as System.Type
    if type != null
        IF _SetValue(type, NULL, uValue)
            return uValue
        endif
        var oError :=  XSharp.Error.VOError( EG_NOVARMETHOD, __function__, nameof(fldName), 2, <object>{wa, fldName})
        oError:Description := oError:Message + i": '{fldName}'"
        throw oError
    endif
    IF Globals.Get(wa, OUT var uGlobal)
        return IVarPut(uGlobal, fldName, uValue)
    ENDIF
    err := Error{EG_NOVAR, nameof(wa), ErrString(EG_NOVAR) + ": " + wa}
    err:FuncSym := __function__
    err:ArgNum := 2
    err:Args := <OBJECT>{wa, fldName}
    THROW err
    LOCAL FUNCTION _SetValue(oType as System.Type, oObject as object, uValue as USUAL) as LOGIC
        if oObject is IDynamicProperties var oDynamic
            TRY
                oDynamic:NoIvarPut(fldName, uValue)
                return true
            CATCH as Exception
                return false
            END TRY
        endif
        var mem := OOPHelpers.GetFieldOrProperty(oType, fldName)
        if mem is FieldInfo var fld
            var oValue := OOPHelpers.ValueConvert(uValue, fld:FieldType)
            if ! fld:IsPublic
                if ! IsMemberAccessible(fld, fld:IsPrivate, fld:IsFamilyOrAssembly)
                    return FALSE
                endif
            endif

            fld:SetValue(oObject, oValue)
            return TRUE
        elseif mem is PropertyInfo var prop .and. prop:CanWrite
            if ! prop:SetMethod:IsPublic
                if ! IsMemberAccessible(prop, prop:SetMethod:IsPrivate, prop:SetMethod:IsFamilyOrAssembly)
                    return FALSE
                endif
            endif
            var oValue := OOPHelpers.ValueConvert(uValue, prop:PropertyType)
            prop:SetValue(oObject, oValue)
            return TRUE
        endif
        RETURN FALSE
    END FUNCTION

/// <exclude />
FUNCTION __AreaEval<T>(area AS USUAL, action AS @@Func<T>) AS T
    LOCAL curArea := RuntimeState.CurrentWorkarea AS DWORD
    LOCAL newArea := _Select( area ) AS DWORD
    LOCAL result  := DEFAULT(T) AS T
    IF newArea > 0
        RuntimeState.CurrentWorkarea := newArea

        TRY
            result := action()
        FINALLY
            RuntimeState.CurrentWorkarea := curArea
        END TRY
    ELSE
        THROW Error.VoDbError( EG_ARG, EDB_BADALIAS, __FUNCTION__, NAMEOF(area),1, <OBJECT>{area}  )
    ENDIF
    RETURN result


/// <exclude />
FUNCTION __AreaEval(area AS USUAL, action AS System.Action) AS LOGIC
    LOCAL curArea := RuntimeState.CurrentWorkarea AS DWORD
    LOCAL newArea := _Select( area ) AS DWORD
    LOCAL result  := FALSE AS LOGIC
    IF newArea > 0
        RuntimeState.CurrentWorkarea := newArea
        TRY
            action()
            result := TRUE
        FINALLY
            RuntimeState.CurrentWorkarea := curArea
        END TRY
    ELSE
        THROW Error.VoDbError( EG_ARG, EDB_BADALIAS, __FUNCTION__, NAMEOF(area),1, <OBJECT>{area}  )
    ENDIF
    RETURN result


/// <exclude />
[NeedsAccessToLocals(FALSE)];
FUNCTION __MemVarGet(cName AS STRING) AS USUAL
    RETURN XSharp.MemVar.Get(cName)


/// <exclude />
[NeedsAccessToLocals(FALSE)];
FUNCTION __MemVarGetSafe(cName AS STRING) AS USUAL
    RETURN XSharp.MemVar.GetSafe(cName)


/// <exclude />
[NeedsAccessToLocals(TRUE)];
FUNCTION __MemVarPut(cName AS STRING, uValue AS USUAL) AS USUAL
    RETURN XSharp.MemVar.Put(cName, uValue)


/// <exclude />
[NeedsAccessToLocals(FALSE)];
FUNCTION __VarGet(cName AS STRING) AS USUAL
    // first we try to access a field with this name
    VAR nPos := FieldPos(cName)
    LOCAL result AS USUAL
    IF  nPos > 0
        #pragma warnings (165, off) // result is not initialized
        VoDb.FieldGet(nPos, REF result)
        #pragma warnings (165, default)
        RETURN result
    ENDIF
    // Then a global
    IF Globals.Get(cName, OUT result)
        RETURN result
    ENDIF
    // And finally a memory variable
    RETURN __MemVarGet(cName)

/// <exclude />
[NeedsAccessToLocals(FALSE)];
FUNCTION __VarGetSafe(cName AS STRING) AS USUAL
    // first we try to access a field with this name
    IF FieldPos(cName) > 0
        RETURN __FieldGet(cName)
    ENDIF
    // Then a global
    IF Globals.Get(cName, OUT VAR result)
        RETURN result
    ENDIF
    // And finally a memory variable
    RETURN __MemVarGetSafe(cName)

/// <exclude />
[NeedsAccessToLocals(TRUE)];
FUNCTION __VarPut(cName AS STRING, uValue AS USUAL) AS USUAL
    // first we try to access a field with this name
    IF FieldPos(cName) > 0
        RETURN __FieldSet(cName, uValue)
    ENDIF
    // Then a global
    IF Globals.Put(cName, uValue)
        RETURN uValue
    ENDIF
    // And finally a memory variable
    RETURN __MemVarPut(cName, uValue)



    // ALIAS->(DoSomething())
    // is sometimes translated to
    // __pushWorkarea( alias ) ; DoSomething() ; __popWorkArea()
    // can also be come __AreaEval(..)

/// <exclude />
FUNCTION __pushWorkarea( alias AS USUAL ) AS VOID
    LOCAL newArea := @@Select( alias ) AS DWORD
    IF newArea > 0
        RuntimeState.PushCurrentWorkarea( newArea )
    ELSE
        THROW Error.VoDbError( EG_ARG, EDB_BADALIAS, <OBJECT>{ alias } )
    ENDIF
    RETURN

/// <exclude />
FUNCTION __popWorkarea() AS VOID
    RuntimeState.PopCurrentWorkarea()
    RETURN


/// <exclude />
FUNCTION __MemVarInit() AS INT STRICT
    RETURN XSharp.MemVar.InitPrivates(FALSE)


/// <exclude />
FUNCTION __MemVarInit(lFromRuntime AS LOGIC) AS INT STRICT
    RETURN XSharp.MemVar.InitPrivates(lFromRuntime)

/// <exclude />
FUNCTION __MemVarInit(oOwner as OBJECT) AS INT STRICT
    RETURN XSharp.MemVar.InitPrivates(oOwner)


/// <exclude />
FUNCTION __MemVarRelease(nLevel AS INT) AS LOGIC  STRICT
    RETURN XSharp.MemVar.ReleasePrivates(nLevel)



/// <exclude />
FUNCTION __MemVarDecl(name AS STRING, _priv AS LOGIC) AS VOID  STRICT
    XSharp.MemVar.Add(name, _priv)
    RETURN



/// <exclude />
FUNCTION __InitLocalsLayout(cache REF LocalLayout, names AS STRING[]) AS LocalLayout STRICT
    VAR layout := LocalLayout{names}
    RETURN System.Threading.Interlocked.CompareExchange<LocalLayout>(REF cache, layout, NULL) ?? layout

/// <exclude />
FUNCTION __LocalsEnterLayout(layout AS LocalLayout, accessor AS Func<INT, LOGIC, USUAL, USUAL>, writable AS LOGIC) AS VOID STRICT
    XSharp.MemVar.CheckCurrent():EnterLocals(layout, accessor, writable)

/// <exclude />
FUNCTION __LocalsExit() AS VOID STRICT
    XSharp.MemVar.CheckCurrent():ExitLocals()

/// <exclude />
FUNCTION __LocalPut(name AS STRING, uValue IN USUAL) AS VOID STRICT
    XSharp.MemVar.LocalPut(name, uValue)


/// <exclude />
FUNCTION __LocalsClear() AS VOID STRICT
    XSharp.MemVar.ClearLocals()

/// <exclude />
FUNCTION __LocalsClear(hadLocals as LOGIC) AS VOID STRICT
    IF ! hadLocals
        XSharp.MemVar.ClearLocals()
    ENDIF

/// <exclude />
FUNCTION __LocalsUpdated() AS LOGIC STRICT
    RETURN XSharp.MemVar.LocalsUpdated()

FUNCTION __HasLocals() as LOGIC STRICT
    RETURN XSharp.MemVar.HasLocals()

/// <exclude />
FUNCTION __LocalGet(name AS STRING) AS USUAL STRICT
    RETURN XSharp.MemVar.LocalGet(name)


/// <exclude />
FUNCTION __UsualEnumerator(u IN USUAL) AS ARRAY
    IF u:IsArray
        RETURN (ARRAY) u
    ENDIF
    LOCAL o := __Usual.ToObject(u) AS OBJECT
    IF o IS System.Collections.IEnumerable VAR list
        LOCAL a AS ARRAY
        a := ArrayNew()
        FOREACH VAR oElement IN list
            AAdd(a, oElement)
        NEXT
        RETURN a
    ENDIF
    VAR error := __Usual.ConversionError("ARRAY",TYPEOF(ARRAY),u)
    error:Description := "The usual value cannot be enumerated because it does not contain an array"
    THROW error


/// <summary>String comparison that follows the VFP rules for SET EXACT ON.</summary>
INTERNAL STATIC CLASS ExactStringHelpers

    // VFP pads the shorter string with blanks before comparing, so the trailing blanks
    // of both strings do not count. Only blanks: a Chr(0) or a tab is a character.
    INTERNAL STATIC METHOD EqualsIgnoringTrailingBlanks(strLHS AS STRING, strRHS AS STRING) AS LOGIC
        LOCAL nLHS, nRHS AS INT
        IF strLHS == NULL .OR. strRHS == NULL
            RETURN strLHS == NULL .AND. strRHS == NULL
        ENDIF
        nLHS := LengthWithoutTrailingBlanks(strLHS)
        nRHS := LengthWithoutTrailingBlanks(strRHS)
        RETURN nLHS == nRHS .AND. String.CompareOrdinal(strLHS, 0, strRHS, 0, nLHS) == 0
    END METHOD

    INTERNAL STATIC METHOD LengthWithoutTrailingBlanks(strValue AS STRING) AS INT
        LOCAL nLength AS INT
        nLength := strValue:Length
        DO WHILE nLength > 0 .AND. strValue[nLength - 1] == c' '
            nLength--
        ENDDO
        RETURN nLength
    END METHOD

END CLASS
