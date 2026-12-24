//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System.Collections.Generic
USING XSharp.RDD.Support
USING XSharp.Internal

/// <include file="XSharp.VFP.Docs.xml" path="doc/CreateObject/*" />
[FoxProFunction("CREATEOBJECT", FoxFunctionCategory.ClassAndObject, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION CreateObject(cClassName, _args ) AS OBJECT CLIPPER
    // The pseudo function _ARGS() returns the Clipper arguments array
    VAR aArgs := _ARGS()
    IF PCount() > 0 .AND. IsString(cClassName)
        aArgs[__ARRAYBASE__] := __FindBaseClass(cClassName)
    ENDIF
    RETURN __SetDefaultName(CreateInstance(aArgs))

INTERNAL FUNCTION __SetDefaultName(oObject AS OBJECT) AS OBJECT
    FoxClassInfo.SetDefaultName(oObject)
    RETURN oObject

/// <summary>
/// The VFP base classes Cursor and Control have another name in XSharp.VFP.UI, because Windows Forms also has
/// classes with these names. A class in the program with one of these names has priority.
/// There are two CursorAdapter classes: the one in XSharp.Data works, the one in XSharp.VFP.UI is empty.
/// Which of them FindClass() returns depends on the order in which the assemblies were loaded.
/// </summary>
INTERNAL FUNCTION __FindBaseClass(cClassName AS STRING) AS STRING
    LOCAL cResult AS STRING
    IF String.Equals(cClassName, "Cursor", StringComparison.OrdinalIgnoreCase)
        cResult := "XSharp.VFP.UI.DbCursor"
    ELSEIF String.Equals(cClassName, "Control", StringComparison.OrdinalIgnoreCase)
        cResult := "XSharp.VFP.UI.FoxControl"
    ELSEIF String.Equals(cClassName, "CursorAdapter", StringComparison.OrdinalIgnoreCase)
        cResult := "XSharp.VFP.CursorAdapter"
    ELSE
        RETURN cClassName
    ENDIF
    VAR oType := FindClass(cClassName)
    IF (oType == NULL .OR. oType:FullName == "XSharp.VFP.UI.CursorAdapter") .AND. FindClass(cResult) != NULL
        RETURN cResult
    ENDIF
    RETURN cClassName
END FUNCTION

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/newobject/*" />
[FoxProFunction("NEWOBJECT", FoxFunctionCategory.ClassAndObject, FoxEngine.LanguageCore, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION NewObject(cClassName, cModule, cInApplication, eParameter1, eParameter2) AS OBJECT CLIPPER
    // In VFP cModule is the class library (.vcx / .prg) and cInApplication the .app / .exe that contains it.
    // In X# these are compiled into assemblies, so the class is found by its name, like CREATEOBJECT() does.
    // The files do not have to exist, and cInApplication is not used.
    VAR nCount := PCount()
    IF nCount >= 2 .AND. IsString(cClassName) .AND. IsString(cModule)
        cClassName := __FindClassInLibrary(cClassName, cModule)
    ENDIF
    IF IsString(cClassName)
        cClassName := __FindBaseClass(cClassName)
    ENDIF

    // Init params start after cClassName, skipping cModule/cInApp if present
    VAR nInitStart := IIF(nCount >= 3, 4, IIF(nCount >= 2, 3, 2))
    VAR nInitCount := nCount - nInitStart + 1

    IF nInitCount <= 0
        RETURN __SetDefaultName(CreateInstance(cClassName))
    ENDIF

    // NOTE: this project is compiled with 1-based array, so uArgs[1] is the
    //       first element.
    VAR uArgs := USUAL[]{nInitCount + 1}
    uArgs[__ARRAYBASE__] := cClassName
    FOR VAR i := 1 TO nInitCount
        uArgs[__ARRAYBASE__ + i] := _GetFParam(nInitStart + i - 1)
    NEXT

    RETURN __SetDefaultName(CreateInstance(uArgs))
END FUNCTION

/// <summary>
/// When several libraries have a class with the same name, prefer the class in the namespace that has the name
/// of the library: for listener.vcx this is listener.ClassName. Spaces in the file name become underscores,
/// otherwise the name is returned unchanged.
/// </summary>
INTERNAL FUNCTION __FindClassInLibrary(cClassName AS STRING, cLibrary AS STRING) AS STRING
    VAR cNameSpace := JustStem(cLibrary):Trim():Replace(' ', '_')
    IF ! String.IsNullOrEmpty(cNameSpace) .AND. ! String.IsNullOrWhiteSpace(cClassName)
        VAR cFullName := cNameSpace + "." + cClassName
        IF FindClass(cFullName) != NULL
            RETURN cFullName
        ENDIF
    ENDIF
    RETURN cClassName
END FUNCTION

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/createobjectex/*" />
[FoxProFunction("CREATEOBJECTEX", FoxFunctionCategory.ClassAndObject, FoxEngine.Interop, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION CreateObjectEx(cClsIdOrcProgId, cComputerName , cIID ) AS OBJECT CLIPPER
    // The pseudo function _ARGS() returns the Clipper arguments array
    RETURN CreateInstance(_ARGS())


INTERNAL PROCEDURE RddInit() AS VOID _INIT3
    // Make sure that the VFP dialect has the DBFVFP driver as default RDD
    RddSetDefault("DBFVFP")
    RuntimeState.SetValue(Set.CollateFox,"MACHINE")
    RuntimeState.SetValue(Set.MemoWidth, 50)
    RuntimeState.SetValue(Set.Near, FALSE)
    RuntimeState.SetValue(Set.SqlAnsi, FALSE)
    RuntimeState.SetValue(Set.FoxLock, TRUE)
    RuntimeState.AutoOrder := 0
    RuntimeState.Eof :=  TRUE
    RuntimeState.MemoBlockSize := 64
RETURN


Function SetFoxCollation(cCollation as STRING) AS STRING
    local cOld := RuntimeState.GetValue<STRING>(Set.CollateFox) AS STRING
    local aAllowed as STRING[]
    LOCAL lOk := FALSE as LOGIC
    LOCAL cValue := cCollation as STRING
    aAllowed := System.Enum.GetNames(typeof(XSharp.FoxCollations))
    cValue := cValue:Trim():ToUpper()
    FOREACH VAR cEnum in aAllowed
        IF String.Compare(cValue, cEnum, StringComparison.OrdinalIgnoreCase) == 0
            lOk := TRUE
            EXIT
        ENDIF
    NEXT
    IF lOk
        RuntimeState.SetValue(Set.CollateFox,cValue)
    ELSE
        local oError as Error
        oError := Error.ArgumentError(__FUNCTION__, nameof(cCollation), 1, {cCollation})
        oError:Description := __VfpStr(VFPErrors.VFP_COLLATION_NOT_FOUND, cCollation)
        oError:Throw()
    ENDIF
    RETURN cOld

/// <include file="VfpRuntimeDocs.xml" path="Runtimefunctions/icase/*" />
[FoxProFunction("ICASE", FoxFunctionCategory.General, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
function ICase(lCondition, eResult, lCondition2, eResult2, eOtherwiseResult) as usual CLIPPER
    LOCAL nCount := PCount() AS LONG
    // loop through the actual parameters. The odd parameters should be logic
    // the even parameters are return values for their siblings.
    for var nI := 1 to nCount-1 step 2
        local cond := _GetFParam(nI) as logic
        if cond
            return _GetFParam(nI+1)
        endif
    next
    // no conditions are met, if the # of parameters is odd then return the last value
    if nCount % 2 == 1
        return _GetFParam(nCount)
    endif
    // the # of parameters is even. When >= 2 then get the type of parameter 2 and return an empty value
    if PCount() >= 2
        var type := UsualType(_GetFParam(2))
        return EmptyUsual(type)
    ENDIF
    // when they call this function with < 2 parameters then we have no idea what return type they expect...
    return NIL

FUNCTION __VfpStr( resid AS DWORD , args PARAMS OBJECT[]) AS STRING
    // Strings are stored in a Managed resource with a name
    // the name matches the enum names
    // convert the id to the enum and get its name
    LOCAL strId  AS STRING
    LOCAL strMessage AS STRING
    strId := Enum.GetName( TYPEOF(VFPErrors) , resid)
    IF !String.IsNullOrEmpty(strId)
        strMessage := XSharp.Messages.GetString( strId )
        IF String.IsNullOrEmpty( strMessage )
            strMessage := ": canot load string resource '" + strId + "'"
        ELSEIF args != null .and. args:Length > 0
            strMessage := String.Format(strMessage, args)
        ENDIF
    ELSE
        strMessage := "Cannot find string for error number "+resid:ToString()
    ENDIF
    RETURN strMessage

/// <include file="VFPDocs.xml" path="Runtimefunctions/vartype/*" />
FUNCTION VarType( eExpression AS USUAL) AS STRING
    RETURN VarType(eExpression, FALSE)

/// <include file="VFPDocs.xml" path="Runtimefunctions/vartype/*" />
[FoxProFunction("VARTYPE", FoxFunctionCategory.ClassAndObject, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION VarType( eExpression AS USUAL, lNullDataType AS LOGIC) AS STRING
    IF IsNil(eExpression)
        IF ! lNullDataType
            RETURN "L"
        ELSE
            RETURN "U"
        ENDIF
    ENDIF
    local result as string
    if eExpression IS __FoxArray VAR aFoxArray
        if ALen(aFoxArray) > 0
            eExpression := aFoxArray[1]
            IF IsNil(eExpression)
                result := "L"
            ELSE
                result := ValType(eExpression)
            ENDIF
        else
            result := "U"
        endif
    else

        result := ValType(eExpression)
    endif
    RETURN result

FUNCTION __VfpVarType( cb AS ICodeblock, lNullDataType := FALSE AS LOGIC) AS STRING
    LOCAL uResult AS USUAL
    TRY
        uResult := Eval(cb)
    CATCH e AS Error
        IF e:Gencode == EG_NOVAR .OR. e:Gencode == EG_NOVARMETHOD .OR. e:Gencode == EG_NOALIAS
            RETURN "U"
        ENDIF
        THROW
    CATCH
        THROW
    END TRY

    // If success, then we call the original VarType() function.
    RETURN @@VarType(uResult, lNullDataType)
