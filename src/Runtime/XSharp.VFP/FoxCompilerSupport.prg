//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
// functions used by the compiler.
// These functions allow the assignment to an array to be interpreted as an array fill.
// This also contains the push / pop code to allow access to WITH variables outside of the
// function where they are declared.


USING XSharp.Internal
USING XSharp.RDD
USING XSharp.RDD.Support
USING System.Collections.Generic
USING System.Reflection
/// <exclude />
PROCEDURE RegisterFoxMemVarSupport AS VOID INIT3
    oVFPErrorMessage := __VfpStr
    DbRuleEvaluation.CompilePredicate := XSharp.Data.Sql.SqlEngine.CompileCheckPredicate
    XSharp.RuntimeState.DialectChanged += DialectChanged
    InitFoxState()
RETURN


INTERNAL FUNCTION InitFoxState() AS VOID
    // make sure the class constructor gets called
    #pragma warnings(219, off) // variable is assigned but not used
    VAR x := XSharp.MemVar{"InitTheClass",42}
    #pragma warnings(219, default)

    XSharp.MemVar.Put := __FoxMemVarPut
    XSharp.RuntimeState.AutoLock    := __FoxAutoLock
    XSharp.RuntimeState.AutoUnLock  := __FoxAutoUnLock

    XSharp.__Array.FoxArrayHelpers:ADel         := XSharp.VFP.Functions.ADel
    XSharp.__Array.FoxArrayHelpers:ALen         := XSharp.VFP.Functions.FoxALen
    XSharp.__Array.FoxArrayHelpers:AIns         := XSharp.VFP.Functions.FoxAIns
    XSharp.__Array.FoxArrayHelpers:ShowArray    := XSharp.VFP.Functions.ShowFoxArray
RETURN

INTERNAL FUNCTION ClearFoxState as VOID
    XSharp.MemVar.Initialize()
    XSharp.RuntimeState.AutoLock    := NULL
    XSharp.RuntimeState.AutoUnLock  := NULL
    XSharp.__Array.FoxArrayHelpers:Reset()



RETURN


/// <include file="XSharp.VFP.Docs.xml" path="doc/DialectChanged/*" />
INTERNAL FUNCTION DialectChanged(oldDialect as XSharpDialect, newDialect as XSharpDialect) AS VOID
IF oldDialect != newDialect
    if newDialect == XSharpDialect.FoxPro
        InitFoxState()
    else
        ClearFoxState()
    endif
ENDIF



// Automatically lock a record in the FoxPro dialect
/// <exclude />
FUNCTION __FoxAutoLock() AS VOID
    LOCAL oRdd := CoreDb.CWA(__FUNCTION__) AS IRdd
    IF oRdd != null .and. oRdd:Shared .AND. !(oRdd IS IVfpBuffering VAR buffer .AND. buffer:BufferMode > 1)
        VAR locked := oRdd:RecInfo(DBRI_LOCKED, NULL, NULL)
        IF locked IS LOGIC var lIsLocked .and. ! lIsLocked
            VAR lockInfo    := DbLockInfo{}
            lockInfo:Method := DbLockInfo.LockMethod.Exclusive
            lockInfo:RecId  := oRdd:RecNo
            oRdd:Lock(REF lockInfo)
            IF ! lockInfo:Result
                NOP
            ENDIF
        ENDIF
    ENDIF
    RETURN

// Automatically unlock a record in the FoxPro dialect
/// <exclude />
FUNCTION __FoxAutoUnLock() AS VOID
    LOCAL oRdd := CoreDb.CWA(__FUNCTION__) AS IRdd
    IF oRdd != null .and. oRdd:Shared .AND. !(oRdd IS IVfpBuffering VAR buffer .AND. buffer:BufferMode > 1)
        ReleaseFoxRecord(oRdd)
    ENDIF
    RETURN

INTERNAL FUNCTION ReleaseFoxRecord(rdd AS IRdd) AS VOID
    VAR record := rdd:RecNo
    IF !(rdd IS IVfpBufferedDml VAR fox) .OR. !RuntimeState.GetValue<LOGIC>(Set.MultiLocks) .OR. ;
            !(LOGIC)rdd:RecInfo(DBRI_LOCKED, NULL, NULL)
        rdd:UnLock(record)
        RETURN
    ENDIF
    LOCAL released := FALSE AS LOGIC
    TRY
        released := fox:UnlockShared(record)
    FINALLY
        // Unlike explicit UNLOCK, automatic cleanup releases its own lock on a sibling conflict.
        IF !released
            VAR failure := RuntimeState.LastRddError
            IF rdd:UnLock(record)
                RuntimeState.LastRddError := failure
            ENDIF
        ENDIF
    END TRY
    _DbThrowErrorOnFailure("DbAutoUnLock", released)
    RETURN


/// <include file="XSharp.VFP.Docs.xml" path="doc/__FoxMemVarPut/*" />
INTERNAL FUNCTION __FoxMemVarPut(cName AS STRING, uValue AS USUAL) AS USUAL
    VAR current :=  XSharp.MemVar.GetSafe(cName)
    IF XSharp.RuntimeState.CompilerOptionFox2
        IF current IS __FoxArray .AND. uValue IS NOT __FoxArray
            RETURN __FoxFillArray(current, uValue )
        ENDIF
    ENDIF
    RETURN XSharp.MemVar._Put(cName, uValue)

/// <include file="XSharp.VFP.Docs.xml" path="doc/__FoxAssign/*" />
FUNCTION __FoxAssign(uLHS AS USUAL, uValue AS USUAL) AS USUAL
    IF uLHS IS __FoxArray VAR aFoxArray
        IF uValue IS __FoxArray
            RETURN uValue
        ELSEIF uValue IS __Array VAR aValue
            aFoxArray:__AssignFrom(aValue)
            RETURN aFoxArray
        ELSE
           RETURN __FoxFillArray(uLHS, uValue )
        ENDIF
    ELSE
        RETURN uValue
    ENDIF
/// <include file="XSharp.VFP.Docs.xml" path="doc/__FoxFillArray/*" />
FUNCTION __FoxFillArray(uArray AS USUAL, uValue AS USUAL) AS USUAL
    IF IsArray(uArray) .AND. ! IsArray(uValue)
        LOCAL oldArray := uArray AS ARRAY
        IF oldArray IS __FoxArray VAR foxArray
            foxArray:__Fill(uValue)
            RETURN foxArray
        ENDIF
    ENDIF
    RETURN uArray

/// <summary>
/// Resize a VFP array (DIMENSION). This overload takes sizes of any numeric type (INT, FLOAT, USUAL),
/// so that for example DIMENSION aKeys[TAGCOUNT()] compiles; decimals are truncated, like in VFP.
/// </summary>
/// <exclude />
FUNCTION __FoxRedim(uCurrent AS USUAL, nRows AS USUAL, nCols := 0 AS USUAL) AS __FoxArray
    RETURN __FoxRedim(uCurrent, (DWORD) nRows, (DWORD) nCols)

/// <include file="XSharp.VFP.Docs.xml" path="doc/__FoxRedim/*" />
FUNCTION __FoxRedim(uCurrent AS USUAL, nRows AS DWORD, nCols := 0 AS DWORD) AS __FoxArray
    LOCAL result := NULL AS __FoxArray
    IF IsArray(uCurrent)
        LOCAL oldArray := uCurrent AS ARRAY
        IF oldArray IS __FoxArray VAR foxArray
            result := foxArray:ReDim(nRows, nCols)
        ENDIF
    ENDIF
    IF result == NULL
        result := __FoxArray{nRows, nCols}
    ENDIF
    RETURN result

/// <include file="XSharp.VFP.Docs.xml" path="doc/__FoxArrayAccess/*" />
FUNCTION __FoxArrayAccess(cName AS STRING, uValue AS USUAL, nIndex1 AS USUAL, nIndex2 AS USUAL) AS USUAL
    IF uValue IS  __FoxArray VAR fa .and. IsNumeric(nIndex1) .and. IsNumeric(nIndex2) .and. fa:MultiDimensional
        RETURN fa[nIndex1, nIndex2]
    ENDIF
    IF _HasClipFunc(cName)
        RETURN _CallClipFunc(cName, {nIndex1, nIndex2})
    ENDIF
    IF XSharp.MemVar.TryGet(cName, OUT VAR _)
        THROW Error{__VfpStr(VFPErrors.VFP_VARIABLE_NOT_ARRAY, cName)}
    ELSE
        THROW Error{__VfpStr(VFPErrors.VFP_VARIABLE_DOES_NOT_EXIST, cName)}
    ENDIF

/// <include file="XSharp.VFP.Docs.xml" path="doc/__FoxArrayAccess_2/*" />
FUNCTION __FoxArrayAccess(cName AS STRING, uValue AS USUAL, nIndex1 AS USUAL) AS USUAL
    IF uValue IS  __FoxArray VAR fa .and. IsNumeric(nIndex1)
        RETURN fa[nIndex1]
    ENDIF
    IF _HasClipFunc(cName)
        RETURN _CallClipFunc(cName, {nIndex1})
    ENDIF
    IF XSharp.MemVar.TryGet(cName, OUT VAR _)
        THROW Error{__VfpStr(VFPErrors.VFP_VARIABLE_NOT_ARRAY, cName)}
    ELSE
        THROW Error{__VfpStr(VFPErrors.VFP_VARIABLE_DOES_NOT_EXIST, cName)}
    ENDIF


/// <include file="XSharp.VFP.Docs.xml" path="doc/__GetFoxWithStack/*" />
INTERNAL FUNCTION __GetFoxWithStack() AS Stack<OBJECT>
    LOCAL stack as Stack<OBJECT>
    stack := XSharp.RuntimeState.GetValue<Stack<Object>>(Set.WithStack)
    if stack == NULL
        stack := Stack<OBJECT>{}
        XSharp.RuntimeState.SetValue(Set.WithStack, stack)
    ENDIF
    return stack

/// <include file="XSharp.VFP.Docs.xml" path="doc/__FoxPushWithBlock/*" />
FUNCTION __FoxPushWithBlock(oVar as OBJECT) AS VOID
    LOCAL stack := __GetFoxWithStack() as Stack<OBJECT>
    stack:Push(oVar)
    RETURN

/// <include file="XSharp.VFP.Docs.xml" path="doc/__FoxPopWithBlock/*" />
FUNCTION __FoxPopWithBlock() AS OBJECT
    LOCAL stack := __GetFoxWithStack() as Stack<OBJECT>
    if stack:Count > 0
        return stack:Pop()
    ENDIF
    var error := Error{__VfpStr(VFPErrors.VFP_WITH_STACK_EMPTY)}
    error:Gencode := EG_NULLVAR
    error:FuncSym := ProcName(1)
    error:SetStackTrace(ErrorStack(1))
    THROW error
/// <include file="XSharp.VFP.Docs.xml" path="doc/__FoxGetWithExpression/*" />
FUNCTION __FoxGetWithExpression() AS OBJECT
    LOCAL stack := __GetFoxWithStack() AS Stack<OBJECT>
    IF stack:Count > 0
        RETURN stack:Peek()
    ENDIF
    VAR error := Error{__VfpStr(VFPErrors.VFP_WITH_STACK_EMPTY)}
    error:Gencode := EG_NULLVAR
    error:FuncSym := ProcName(1)
    error:SetStackTrace(ErrorStack(1))
    THROW error


/// <include file="XSharp.VFP.Docs.xml" path="doc/__IVarGetOrSend/*" />
function __IVarGetOrSend(oObj as usual, cName as string, nIndex as long) as usual
    return __IVarGetOrSendArgs(oObj, cName, <usual>{nIndex})

/// <include file="XSharp.VFP.Docs.xml" path="doc/__IVarGetOrSend_2/*" />
function __IVarGetOrSend(oObj as usual, cName as string, nIndex1 as long, nIndex2 as long) as usual
    return __IVarGetOrSendArgs(oObj, cName, <usual>{nIndex1, nIndex2})

/// <include file="XSharp.VFP.Docs.xml" path="doc/__IVarGetOrSend_2/*" />
/// The compiler calls the versions with USUAL arguments: a method can have parameters of any type.
/// The versions with LONG arguments are for code that was compiled before these existed.
function __IVarGetOrSend(oObj as usual, cName as string, uArg1 as usual, uArg2 as usual) as usual
    return __IVarGetOrSendArgs(oObj, cName, <usual>{uArg1, uArg2})

/// <include file="XSharp.VFP.Docs.xml" path="doc/__IVarGetOrSend/*" />
function __IVarGetOrSend(oObj as usual, cName as string, args params usual[]) as usual
    return __IVarGetOrSendArgs(oObj, cName, args)

static function __IVarGetOrSendArgs(oObj as usual, cName as string, args as usual[]) as usual
    var members := __CheckParams(oObj, cName)
    // this returns an array with the members (there may be more when the method is overloaded)
    if members:Length > 0
        if members[1] is MethodInfo
            return __InternalSend(oObj, cName, args)
        endif
    elseif ! __HasDynamicProperty(oObj, cName)
        // also not a property added at run time (ADDPROPERTY)
        local oType := ((object) oObj):GetType() as System.Type
        Throw Exception{i"Class '{oType:Name}' does not have a member with the name '{cName}'"}
    endif
    return __FoxGetMemberElement(oObj, cName, args)

/// <summary>
/// The value of oObj.Name(args) when Name is not a method: an element of a member array such as
/// oGroup.Buttons(2), oGrid.Columns(1) and oForm.Controls(1), or of a property with an array or an object.
/// </summary>
/// <exclude />
function __FoxGetMemberElement(oObj as object, cName as string, args as usual[]) as usual
    if args:Length > 0
        // PROPERTY Buttons[i AS INT]
        var oIndexed := __FindIndexedProperty(oObj:GetType(), cName, args)
        if oIndexed != null
            return __GetIndexedValue(oObj, oIndexed, args)
        endif
    endif
    local uValue := IVarGet(oObj, cName) as usual
    if args:Length == 1 .and. IsNumeric(args[1]) .and. IsObject(uValue)
        if (object) uValue is System.Collections.IList var oList .and. __IsFoxMemberArray(oObj, cName, oList)
            // These collections of Windows Forms start with 0, but in VFP the first element is 1
            return oList[(long) args[1] - 1]
        endif
    endif
    return __FoxIndexMember(uValue, cName, args)

/// Is this collection a member array in VFP, such as Controls and Columns?
static function __IsFoxMemberArray(oObj as object, cName as string, oList as System.Collections.IList) as logic
    if oList:GetType():FullName:StartsWith("System.Windows.Forms.")
        return true
    endif
    foreach var oMember in oObj:GetType():GetMember(cName, MemberTypes.Property, BindingFlags.Instance+BindingFlags.IgnoreCase+BindingFlags.Public)
        if oMember:DeclaringType:Assembly:GetName():Name == "XSharp.VFP.UI"
            return true
        endif
    next
    return false

/// Find a public property with index parameters that match the arguments. A type can have more than one with the same name.
static function __FindIndexedProperty(oType as System.Type, cName as string, args as usual[]) as PropertyInfo
    foreach var oMember in oType:GetMember(cName, MemberTypes.Property, BindingFlags.Instance+BindingFlags.IgnoreCase+BindingFlags.Public)
        if oMember is PropertyInfo var oProp .and. oProp:GetGetMethod() != null
            var aPars := oProp:GetIndexParameters()
            if aPars:Length > 0 .and. aPars:Length == args:Length
                var lMatch := true
                for var nPar := 1 to aPars:Length
                    var oParType := aPars[nPar]:ParameterType
                    if oParType == typeof(string)
                        lMatch := lMatch .and. IsString(args[nPar])
                    elseif oParType:IsPrimitive
                        lMatch := lMatch .and. IsNumeric(args[nPar])
                    endif
                next
                if lMatch
                    return oProp
                endif
            endif
        endif
    next
    return null

static function __GetIndexedValue(oObj as object, oProp as PropertyInfo, args as usual[]) as usual
    var aPars   := oProp:GetIndexParameters()
    var aValues := object[]{args:Length}
    for var nPar := 1 to args:Length
        aValues[nPar] := OOPHelpers.ValueConvert(args[nPar], aPars[nPar]:ParameterType)
    next
    try
        return oProp:GetValue(oObj, aValues)
    catch e as TargetInvocationException
        throw Error{e:GetBaseException()}
    end try

/// <include file="XSharp.VFP.Docs.xml" path="doc/__CheckParams/*" />
static function __CheckParams(oObj as object, cName as string) as MemberInfo[]
 if oObj == null
        Throw ArgumentException{"Parameter should not be null", nameof(oObj)}
    endif
    if String.IsNullOrEmpty(cName)
        Throw ArgumentException{"Parameter should not be null or empty", nameof(cName)}
    endif
    local oType as System.Type
    oType := oObj:GetType()
    return oType:GetMember(cName, BindingFlags.Instance+BindingFlags.IgnoreCase+BindingFlags.Public)

/// Does the object have a property with this name that was added at run time (ADDPROPERTY, AddProperty())?
static function __HasDynamicProperty(oObj as object, cName as string) as logic
    if oObj is IDynamicProperties var oDyn
        foreach var cProp in oDyn:GetPropertyNames()
            if String.Compare(cProp, cName, StringComparison.OrdinalIgnoreCase) == 0
                return true
            endif
        next
    endif
    return false

/// <summary>
/// The value of oObj.Name(args) when Name is a property: like in VFP, an array property gives its element,
/// an object (a Collection) gives Item(args), anything else is an error ('Name' is not an array).
/// </summary>
/// <exclude />
function __FoxIndexMember(uValue as usual, cName as string, args as usual[]) as usual
    if args:Length == 0
        return uValue
    endif
    if IsArray(uValue)
        local aValue := uValue as array
        if args:Length == 1
            return aValue[args[1]]
        endif
        return aValue[args[1], args[2]]
    endif
    if IsObject(uValue) .and. ((object) uValue) != null
        if args:Length == 1 .and. ! IsMethod(uValue, "Item")
            // an object with an indexer, such as a .NET collection
            if ! ((object) uValue) is IIndexedProperties
                var oIndexer := __FindIndexedProperty(((object) uValue):GetType(), "Item", args)
                if oIndexer != null
                    return __GetIndexedValue(uValue, oIndexer, args)
                endif
            endif
            if IsString(args[1])
                return uValue[(string) args[1]]
            endif
            return uValue[(long) args[1]]
        endif
        return __InternalSend(uValue, "Item", args)
    endif
    var oError := Error{ArgumentException{i"'{cName:ToUpperInvariant()}' is not an array."}}
    oError:Gencode := EG_ARG
    oError:FuncSym := cName
    throw oError

/// <summary>
/// STORE uValue TO (cName): cName is a VFP name expression, evaluated at run time, like in VFP:
/// a variable ("lnTotal", "m.lnTotal": LOCAL, PRIVATE or PUBLIC, created when it does not exist)
/// or an object property ("THIS.nValue", "loObj.oChild.cName").
/// The caller's LOCALs and THIS are visible because of the NeedsAccessToLocals attribute (/memvar).
/// </summary>
/// <exclude />
[NeedsAccessToLocals(TRUE)];
FUNCTION __FoxStoreTo(cName AS STRING, uValue AS USUAL) AS USUAL
    LOCAL aParts AS STRING[]
    LOCAL nFirst AS LONG
    aParts := cName:Trim():Split(<CHAR>{c'.'})
    nFirst := 1
    IF aParts:Length > 1 .AND. String.Compare(aParts[1]:Trim(), "M", StringComparison.OrdinalIgnoreCase) == 0
        nFirst := 2         // m.lnTotal
    ENDIF
    IF aParts:Length == nFirst
        XSharp.MemVar.Put(aParts[nFirst]:Trim(), uValue)
        RETURN uValue
    ENDIF
    // object path: resolve the owner, then assign its property
    LOCAL uOwner AS USUAL
    LOCAL cPart := aParts[nFirst]:Trim() AS STRING
    IF ! XSharp.MemVar.TryGet(cPart, OUT uOwner)
        THROW Error{EG_NOVAR, nameof(cName), ErrString(EG_NOVAR) + ": " + cPart}
    ENDIF
    FOR VAR nPart := nFirst + 1 TO aParts:Length - 1
        uOwner := IVarGet(uOwner, aParts[nPart]:Trim())
    NEXT
    IVarPut(uOwner, aParts[aParts:Length]:Trim(), uValue)
    RETURN uValue

FUNCTION __VarGetOrCreateFoxArray(cName as STRING) as USUAL
    local uResult := XSharp.MemVar.GetSafe(cName) as usual
    if IsNil(uResult)
        var oMemVar := XSharp.MemVar.Find(cName)
        if oMemVar == NULL
            uResult := __FoxArray{}
            MemVarPut(cName, uResult)
        ENDIF
    endif
    RETURN uResult
