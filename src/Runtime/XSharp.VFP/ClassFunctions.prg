//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Reflection
USING XSharp.RDD
USING XSharp.Internal
USING System.Collections.Generic

/// <include file="VFPRuntimeDocs.xml" path="Runtimefunctions/addproperty/*" />
[FoxProFunction("ADDPROPERTY", FoxFunctionCategory.ClassAndObject, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION AddProperty (oObjectName AS OBJECT, cPropertyName AS STRING, eNewValue := NIL AS USUAL) AS LOGIC
    if (object) oObjectName is XSharp.IDynamicProperties2 var oDynamic
        oDynamic:_AddProperty(cPropertyName, eNewValue,1,"")
    else
        Send(oObjectName,#AddProperty,cPropertyName, eNewValue)
    endif
    return true


/// <include file="VFPRuntimeDocs.xml" path="Runtimefunctions/removeproperty/*" />
[FoxProFunction("REMOVEPROPERTY", FoxFunctionCategory.ClassAndObject, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
function RemoveProperty( oObjectName as object, cPropertyName as string) as logic
    if (object) oObjectName is XSharp.IDynamicProperties2 var oDynamic
        oDynamic:_RemoveProperty(cPropertyName)
    ELSE
        Send(oObjectName,#RemoveProperty,cPropertyName)
    ENDIF
    RETURN TRUE


/// <include file="VFPRuntimeDocs.xml" path="Runtimefunctions/getpem/*" />
[FoxProFunction("GETPEM", FoxFunctionCategory.ClassAndObject, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION GETPEM( uObject as USUAL, cProperty as STRING) as USUAL
    if uObject is string var strObject
        return NIL
    endif
    return IVarGet(uObject, cProperty)

/// <include file="VFPRuntimeDocs.xml" path="Runtimefunctions/pemstatus/*" />
// In X#: nAttribute 0 (changed) always returns .F.; VFP events (Init, Click...) are methods in .NET, so
// nAttribute 3 returns "Method" for them; members declared in the X# runtime or the .NET framework are native,
// the others (and the properties added with AddProperty) are user-defined.
[FoxProFunction("PEMSTATUS", FoxFunctionCategory.ClassAndObject, FoxEngine.LanguageCore, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION PemStatus( uObjectOrClass AS USUAL, cName AS STRING, nAttribute AS LONG ) AS USUAL
    RETURN PemStatusHelper.Status( uObjectOrClass, cName, nAttribute )


INTERNAL STATIC CLASS XSharp.VFP.PemStatusHelper

    // The X# runtime: members declared there are native (not user-defined)
    PRIVATE STATIC INITONLY RuntimeAssemblies := <STRING>{ "XSharp.Core", "XSharp.RT", "XSharp.VFP", "XSharp.VFP.UI", ;
        "XSharp.Data", "XSharp.RDD", "XSharp.SQLRdd", "XSharp.VO", "XSharp.XPP", "XSharp.Harbour", "XSharp.MacroCompiler" } AS STRING[]

    STATIC METHOD Status( uObjectOrClass AS USUAL, cName AS STRING, nAttribute AS LONG ) AS USUAL
        LOCAL oObject := NULL AS OBJECT
        LOCAL oType := NULL AS System.Type
        IF nAttribute < 0 .OR. nAttribute > 6
            THROW ArgumentOutOfRangeException{ nameof(nAttribute), nAttribute, "nAttribute must be between 0 and 6" }
        ENDIF
        IF IsObject( uObjectOrClass )
            oObject := uObjectOrClass
            IF oObject != NULL
                oType := oObject:GetType()
            ENDIF
        ELSEIF IsString( uObjectOrClass )
            oType := FindType( (STRING) uObjectOrClass )
        ENDIF
        cName := iif( cName == NULL, "", cName:Trim() )
        IF oType == NULL .OR. cName:Length == 0
            RETURN NotFound( nAttribute )
        ENDIF
        // A property added at run time (AddProperty, AddObject)
        IF oObject != NULL
            LOCAL oDesc := NULL AS PropertyDescriptor
            IF oObject IS XSharp.VFP.Empty VAR oEmpty
                oDesc := oEmpty:Properties:GetDescriptor( cName )
            ENDIF
            IF oDesc != NULL .AND. oDesc:PropInfo == NULL
                IF oDesc:Visibility == PropertyVisibility.Hidden
                    RETURN NotFound( nAttribute )
                ENDIF
                SWITCH nAttribute
                CASE 2
                    RETURN oDesc:Visibility == PropertyVisibility.Protected
                CASE 3
                    RETURN iif( IsContainedObject( oObject, GetDynamicValue( oObject, cName ) ), "Object", "Property" )
                CASE 4
                CASE 5
                    RETURN TRUE
                OTHERWISE
                    RETURN FALSE
                END SWITCH
            ENDIF
        ENDIF
        VAR oMember := FindMember( oType, cName )
        IF oMember == NULL
            IF oObject IS XSharp.IDynamicProperties VAR oDynamic .AND. ;
                System.Array.Exists( oDynamic:GetPropertyNames(), { n => String.Equals( n, cName, StringComparison.OrdinalIgnoreCase ) } )
                RETURN iif( nAttribute == 3, (USUAL) "Property", (USUAL) ( nAttribute == 4 .OR. nAttribute == 5 ) )
            ENDIF
            RETURN NotFound( nAttribute )
        ENDIF
        VAR nVisibility := Visibility( oMember )
        IF nVisibility == PropertyVisibility.Hidden
            RETURN NotFound( nAttribute )
        ENDIF
        SWITCH nAttribute
        CASE 1
            IF oMember IS PropertyInfo VAR oProp
                VAR oSetter := oProp:GetSetMethod( TRUE )
                RETURN oSetter == NULL .OR. oSetter:IsPrivate
            ELSEIF oMember IS FieldInfo VAR oField
                RETURN oField:IsInitOnly .OR. oField:IsLiteral
            ENDIF
            RETURN FALSE
        CASE 2
            RETURN nVisibility == PropertyVisibility.Protected
        CASE 3
            SWITCH oMember:MemberType
            CASE MemberTypes.Method
                RETURN "Method"
            CASE MemberTypes.Event
                RETURN "Event"
            OTHERWISE
                RETURN iif( oObject != NULL .AND. IsContainedObject( oObject, GetMemberValue( oObject, oMember ) ), "Object", "Property" )
            END SWITCH
        CASE 4
            RETURN ! IsNativeType( BaseDeclaringType( oMember ) )
        CASE 5
            RETURN TRUE
        CASE 6
            RETURN oMember:DeclaringType != oType .AND. ! IsNativeType( BaseDeclaringType( oMember ) )
        OTHERWISE   // 0: changed, not tracked
            RETURN FALSE
        END SWITCH

    PRIVATE STATIC METHOD NotFound( nAttribute AS LONG ) AS USUAL
        RETURN iif( nAttribute == 3, (USUAL) "", (USUAL) FALSE )

    /// The member with that name (case insensitive) declared closest to oType; accessors and
    /// compiler generated members are ignored. Properties win over fields, events and methods.
    PRIVATE STATIC METHOD FindMember( oType AS System.Type, cName AS STRING ) AS MemberInfo
        VAR flags := BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Instance | BindingFlags.Static | BindingFlags.IgnoreCase
        LOCAL oBest := NULL AS MemberInfo
        LOCAL nBestRank := Int32.MaxValue AS LONG
        LOCAL oCurrent := oType AS System.Type
        LOCAL nDepth := 0 AS LONG
        // walk up the hierarchy, so private members of base classes are seen too
        DO WHILE oCurrent != NULL
            FOREACH oMember AS MemberInfo IN oCurrent:GetMember( cName, MemberTypes.Property | MemberTypes.Field | MemberTypes.Method | MemberTypes.Event, flags | BindingFlags.DeclaredOnly )
                IF oMember IS MethodInfo VAR oMethod .AND. oMethod:IsSpecialName
                    LOOP
                ENDIF
                IF oMember:IsDefined( typeof( System.Runtime.CompilerServices.CompilerGeneratedAttribute ), FALSE )
                    LOOP
                ENDIF
                LOCAL nKind AS LONG
                SWITCH oMember:MemberType
                CASE MemberTypes.Property
                    nKind := 0
                CASE MemberTypes.Field
                    nKind := 1
                CASE MemberTypes.Event
                    nKind := 2
                OTHERWISE
                    nKind := 3
                END SWITCH
                VAR nRank := nDepth * 10 + nKind
                IF nRank < nBestRank
                    oBest := oMember
                    nBestRank := nRank
                ENDIF
            NEXT
            IF oBest != NULL
                EXIT
            ENDIF
            oCurrent := oCurrent:BaseType
            nDepth += 1
        ENDDO
        RETURN oBest

    PRIVATE STATIC METHOD Visibility( oMember AS MemberInfo ) AS PropertyVisibility
        LOCAL oMethod := NULL AS MethodBase
        SWITCH oMember:MemberType
        CASE MemberTypes.Property
            VAR oProp := (PropertyInfo) oMember
            oMethod := oProp:GetGetMethod( TRUE )
            IF oMethod == NULL
                oMethod := oProp:GetSetMethod( TRUE )
            ENDIF
        CASE MemberTypes.Event
            oMethod := ((EventInfo) oMember):GetAddMethod( TRUE )
        CASE MemberTypes.Field
            VAR oField := (FieldInfo) oMember
            IF oField:IsPublic
                RETURN PropertyVisibility.Public
            ELSEIF oField:IsPrivate
                RETURN PropertyVisibility.Hidden
            ENDIF
            RETURN PropertyVisibility.Protected
        OTHERWISE
            oMethod := (MethodBase) oMember
        END SWITCH
        IF oMethod == NULL .OR. oMethod:IsPublic
            RETURN PropertyVisibility.Public
        ELSEIF oMethod:IsPrivate
            RETURN PropertyVisibility.Hidden
        ENDIF
        RETURN PropertyVisibility.Protected

    /// The type that first declared the member (for overrides: the class with the original virtual member)
    PRIVATE STATIC METHOD BaseDeclaringType( oMember AS MemberInfo ) AS System.Type
        LOCAL oMethod := NULL AS MethodInfo
        IF oMember IS MethodInfo VAR oMeth
            oMethod := oMeth
        ELSEIF oMember IS PropertyInfo VAR oProp
            oMethod := oProp:GetGetMethod( TRUE )
            IF oMethod == NULL
                oMethod := oProp:GetSetMethod( TRUE )
            ENDIF
        ELSEIF oMember IS EventInfo VAR oEvent
            oMethod := oEvent:GetAddMethod( TRUE )
        ENDIF
        IF oMethod != NULL
            RETURN oMethod:GetBaseDefinition():DeclaringType
        ENDIF
        RETURN oMember:DeclaringType

    /// Members declared in the X# runtime or in the .NET framework are "native"
    PRIVATE STATIC METHOD IsNativeType( oType AS System.Type ) AS LOGIC
        IF oType == NULL
            RETURN TRUE
        ENDIF
        VAR cAssembly := oType:Assembly:GetName():Name
        RETURN System.Array.Exists( RuntimeAssemblies, { n => String.Equals( n, cAssembly, StringComparison.OrdinalIgnoreCase ) } ) .OR. ;
            cAssembly:StartsWith( "System", StringComparison.OrdinalIgnoreCase ) .OR. ;
            cAssembly:StartsWith( "Microsoft.", StringComparison.OrdinalIgnoreCase ) .OR. ;
            String.Equals( cAssembly, "mscorlib", StringComparison.OrdinalIgnoreCase ) .OR. ;
            String.Equals( cAssembly, "netstandard", StringComparison.OrdinalIgnoreCase )

    PRIVATE STATIC METHOD GetMemberValue( oObject AS OBJECT, oMember AS MemberInfo ) AS OBJECT
        TRY
            IF oMember IS PropertyInfo VAR oProp .AND. oProp:GetIndexParameters():Length == 0 .AND. oProp:GetGetMethod( TRUE ) != NULL
                RETURN oProp:GetValue( iif( oProp:GetGetMethod( TRUE ):IsStatic, NULL, oObject ) )
            ELSEIF oMember IS FieldInfo VAR oField
                RETURN oField:GetValue( iif( oField:IsStatic, NULL, oObject ) )
            ENDIF
        CATCH
            NOP
        END TRY
        RETURN NULL

    PRIVATE STATIC METHOD GetDynamicValue( oObject AS OBJECT, cName AS STRING ) AS OBJECT
        TRY
            IF oObject IS XSharp.IDynamicProperties VAR oDynamic
                VAR uValue := oDynamic:NoIvarGet( cName )
                IF IsObject( uValue )
                    RETURN (OBJECT) uValue
                ENDIF
            ENDIF
        CATCH
            NOP
        END TRY
        RETURN NULL

    /// An object added to a container (AddObject, or a control whose Parent is the container)
    PRIVATE STATIC METHOD IsContainedObject( oOwner AS OBJECT, oValue AS OBJECT ) AS LOGIC
        IF oValue == NULL .OR. oValue IS STRING .OR. oValue:GetType():IsValueType
            RETURN FALSE
        ENDIF
        IF oOwner IS XSharp.VFP.Custom VAR oCustom
            FOREACH oChild AS OBJECT IN oCustom:Controls
                IF Object.ReferenceEquals( oChild, oValue )
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        TRY
            VAR oParentProp := oValue:GetType():GetProperty( "Parent", BindingFlags.Public | BindingFlags.Instance | BindingFlags.IgnoreCase )
            IF oParentProp != NULL .AND. oParentProp:GetIndexParameters():Length == 0
                RETURN Object.ReferenceEquals( oParentProp:GetValue( oValue ), oOwner )
            ENDIF
        CATCH
            NOP
        END TRY
        RETURN FALSE

    /// A class name (case insensitive, with or without namespace) in the loaded assemblies
    PRIVATE STATIC METHOD FindType( cClassName AS STRING ) AS System.Type
        IF String.IsNullOrWhiteSpace( cClassName )
            RETURN NULL
        ENDIF
        cClassName := cClassName:Trim()
        VAR oType := System.Type.GetType( cClassName, FALSE, TRUE )
        IF oType != NULL
            RETURN oType
        ENDIF
        FOREACH oAssembly AS Assembly IN AppDomain.CurrentDomain:GetAssemblies()
            LOCAL aTypes AS System.Type[]
            TRY
                aTypes := oAssembly:GetTypes()
            CATCH e AS ReflectionTypeLoadException
                aTypes := e:Types
            CATCH
                LOOP
            END TRY
            FOREACH oCandidate AS System.Type IN aTypes
                IF oCandidate != NULL .AND. ( String.Equals( oCandidate:Name, cClassName, StringComparison.OrdinalIgnoreCase ) .OR. ;
                    String.Equals( oCandidate:FullName, cClassName, StringComparison.OrdinalIgnoreCase ) )
                    RETURN oCandidate
                ENDIF
            NEXT
        NEXT
        RETURN NULL

END CLASS

/// <include file="VFPDocs.xml" path="Runtimefunctions/compobj/*" />
[FoxProFunction("COMPOBJ", FoxFunctionCategory.ClassAndObject, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION CompObj (oExpression1 AS OBJECT, oExpression2 AS OBJECT) AS LOGIC
    RETURN CompObjHelper(oExpression1, oExpression2, 0)

INTERNAL FUNCTION CompObjHelper(oExpression1 AS OBJECT, oExpression2 AS OBJECT, nDepth AS INT) AS LOGIC
    IF oExpression1 == NULL_OBJECT .AND. oExpression2 == NULL_OBJECT
        RETURN TRUE
    ENDIF

    IF oExpression1 == NULL_OBJECT .OR. oExpression2 == NULL_OBJECT
        RETURN FALSE
    ENDIF

    // Guard against cyclic object graphs causing infinite recursion.
    // Returning TRUE (assume equal) at the depth limit mirrors the VFP behaviour of
    // not recursing indefinitely; real cycles are extremely rare in practice.
    LOCAL CONST MAX_COMPOBJ_DEPTH := 50 AS INT
    IF nDepth > MAX_COMPOBJ_DEPTH
        RETURN TRUE
    ENDIF

    var listIVars1 := IvarList(oExpression1)
    var listIVars2 := IvarList(oExpression2)

    // Iterate oExpression1's comparable properties and compare with O(1) lookup into dict2
    LOCAL nComparableCount := 0 AS INT
    FOREACH sym AS SYMBOL in listIVars1

        nComparableCount++

        IF AScan(listIVars2, sym) == 0
            RETURN FALSE
        ENDIF

        VAR uVal1 := (OBJECT) IVarGet(oExpression1, sym)
        VAR uVal2 := (OBJECT) IVarGet(oExpression2, sym)

        IF uVal1 == NULL .AND. uVal2 == NULL
            LOOP
        ENDIF

        IF uVal1 == NULL .OR. uVal2 == NULL
            RETURN FALSE
        ENDIF

        VAR oType := uVal1:GetType()

        IF oType:IsValueType .OR. oType == typeof(STRING)
            IF !uVal1:Equals(uVal2)
                RETURN FALSE
            ENDIF
        ELSE
            IF !CompObjHelper(uVal1, uVal2, nDepth + 1)
                RETURN FALSE
            ENDIF
        ENDIF
    NEXT

    // If oExpression2 has more comparable properties than oExpression1, they differ
    IF nComparableCount != ALen(listIVars2)
        RETURN FALSE
    ENDIF

    RETURN TRUE

/// <include file="VFPDocs.xml" path="Runtimefunctions/aclass/*" />
[FoxArrayInputParameter(1)];
[FoxProFunction("ACLASS", FoxFunctionCategory.ClassAndObject, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION AClass(ArrayName AS USUAL, oExpression AS USUAL) AS DWORD
    LOCAL oType AS Type
    LOCAL aFoxArray AS __FoxArray

    IF ArrayName IS __FoxArray VAR aFox
        aFoxArray := aFox
    ELSE
        VAR cMessage := __VfpStr(VFPErrors.VFP_VARIABLE_NOT_ARRAY, nameof(ArrayName))
        THROW ArgumentException{cMessage}
    ENDIF

    IF IsObject(oExpression)
        oType := ((OBJECT)oExpression):GetType()
    ELSEIF IsString(oExpression)
        VAR cName := (STRING)oExpression
        oType := Type.GetType(cName, FALSE, TRUE)
        IF oType == NULL
            RETURN 0
        ENDIF
    ELSE
        RETURN 0
    ENDIF

    VAR classList := List<STRING>{}

    DO WHILE oType != NULL
        classList:Add(oType:Name:ToUpper())
        oType := oType:BaseType
    ENDDO

    VAR nRows := (DWORD)classList:Count
    IF nRows == 0
        return 0
    endif

    aFoxArray:Resize((INT)nRows)
    FOR VAR i := 0 TO (INT)nRows - 1
        aFoxArray[1+i] := classList[i]
    NEXT

    RETURN nRows
END FUNCTION

/// <include file="VFPDocs.xml" path="Runtimefunctions/asessions/*" />
[FoxArrayInputParameter(1)];
[FoxProFunction("ASESSIONS", FoxFunctionCategory.EnvironmentAndSystem, FoxEngine.DataSession, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION ASessions (ArrayName AS USUAL) AS DWORD
    LOCAL aFoxArray AS __FoxArray
    IF ArrayName IS __FoxArray VAR aFox
        aFoxArray := aFox
    ELSE
        VAR cMessage := __VfpStr(VFPErrors.VFP_VARIABLE_NOT_ARRAY, nameof(ArrayName))
        THROW ArgumentException{cMessage}
    ENDIF

    // The current session is created lazily. The DBC manager also owns
    // an internal session with ID zero, which must not appear in ASESSIONS.
    IF XSharp.RuntimeState.DataSession == NULL_OBJECT
        RETURN 0
    ENDIF
    VAR sessions := XSharp.RDD.DataSession.Sessions
    VAR nRows := 0
    FOREACH VAR session IN sessions
        IF session:Id > 0
            nRows++
        ENDIF
    NEXT
    aFoxArray:ReDim((DWORD)nRows)
    VAR index := 0
    FOREACH VAR session IN sessions
        IF session:Id > 0
            aFoxArray:__SetElement(session:Id, index)
            index++
        ENDIF
    NEXT
    RETURN (DWORD)nRows
END FUNCTION
