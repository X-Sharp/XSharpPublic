//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic
USING System.Reflection
USING System.Runtime.CompilerServices

BEGIN NAMESPACE XSharp.VFP

    /// <summary>
    /// Creates the objects of a DEFINE CLASS that inherits from Form, Grid or another VFP base class that is not a Custom.
    /// This class is used by generated code and by XSharp.VFP.UI.
    /// </summary>
    /// <remarks>
    /// Like in VFP the properties get their values first, then the objects of ADD OBJECT are created, and then Init is called.
    /// The Init of an object that is added to another object must wait until the object has its name, its parent and the
    /// values of the WITH clause.
    /// </remarks>
    /// <exclude/>
    STATIC CLASS FoxObjectCreator
        // Names of the classes of the objects that are being created to be added to a parent
        [ThreadStatic];
        PRIVATE STATIC _adding AS Stack<STRING>
        // Objects that wait for their Init, until they are added to their parent
        PRIVATE STATIC INITONLY _waiting := ConditionalWeakTable<OBJECT, OBJECT>{} AS ConditionalWeakTable<OBJECT, OBJECT>

        /// <summary>Creates an object for ADD OBJECT. The Init of the object waits for InitAdded()</summary>
        /// <param name="oType">The class of the object</param>
        /// <param name="oCreate">Creates the object</param>
        /// <param name="aValues">The WITH clause: a name, its value, the next name, ..</param>
        STATIC METHOD Create(oType AS Type, oCreate AS Func<OBJECT>, aValues PARAMS USUAL[]) AS OBJECT
            VAR oResult := Create(oType:Name, oCreate)
            FOR VAR i := __ARRAYBASE__ TO aValues:Length-2+__ARRAYBASE__ STEP 2
                // WITH Column1.Width = 50 is also possible
                VAR aNames  := ((STRING) aValues[i]):Split('.', ':')
                VAR oTarget := oResult
                VAR nLast   := aNames:Length-1+__ARRAYBASE__
                FOR VAR n := __ARRAYBASE__ TO nLast-1
                    oTarget := IVarGet(oTarget, aNames[n])
                NEXT
                IVarPut(oTarget, aNames[nLast], aValues[i+1])
            NEXT
            RETURN oResult

        STATIC METHOD Create(cClass AS STRING, oCreate AS Func<OBJECT>) AS OBJECT
            IF _adding == NULL
                _adding := Stack<STRING>{}
            ENDIF
            VAR nCount := _adding:Count
            _adding:Push(cClass:Substring(cClass:LastIndexOf('.') + 1))
            TRY
                RETURN oCreate()
            FINALLY
                DO WHILE _adding:Count > nCount
                    _adding:Pop()
                ENDDO
            END TRY

        /// <summary>The properties have their values, and the objects of ADD OBJECT are not added yet.</summary>
        STATIC METHOD PropertiesSet(oObject AS OBJECT) AS VOID
            // In VFP this is the moment for the Load of a form. It is not connected to the Load event of Windows Forms, because that
            // one comes later, when the form is shown.
            IF oObject:GetType():GetProperty("vfpLoad") != NULL
                CallMethod(oObject, "Load", USUAL[]{0})
            ENDIF

        /// <summary>The constructors have finished. Calls Init, unless the object is going to be added to a parent.</summary>
        STATIC METHOD Created(oObject AS OBJECT, args AS USUAL[]) AS VOID
            FoxClassInfo.SetDefaultName(oObject)
            ConnectEvents(oObject)
            IF ! MustWait(oObject)
                CallInit(oObject, args)
            ENDIF

        /// <summary>Must the Init of this object wait until it is added to its parent ?</summary>
        STATIC METHOD MustWait(oObject AS OBJECT) AS LOGIC
            IF _adding == NULL .OR. _adding:Count == 0 .OR. ! String.Equals(_adding:Peek(), oObject:GetType():Name, StringComparison.OrdinalIgnoreCase)
                RETURN FALSE
            ENDIF
            // Only this object: another object with the same class must not wait
            _adding:Pop()
            _adding:Push("")
            _waiting:Add(oObject, oObject)
            RETURN TRUE

        /// <summary>The object has been added to its parent: calls the Init that was waiting. Returns FALSE when there is none.</summary>
        STATIC METHOD InitAdded(oObject AS OBJECT, args AS USUAL[]) AS LOGIC
            IF ! _waiting:Remove(oObject)
                RETURN FALSE
            ENDIF
            CallInit(oObject, args)
            RETURN TRUE

        PRIVATE STATIC METHOD CallInit(oObject AS OBJECT, args AS USUAL[]) AS VOID
            CallMethod(oObject, "Init", args)

        PRIVATE STATIC METHOD CallMethod(oObject AS OBJECT, cName AS STRING, args AS USUAL[]) AS VOID
            VAR oMethod := FindMethod(oObject:GetType(), cName)
            IF oMethod == NULL
                RETURN
            ENDIF
            IF oMethod:IsPublic
                Send(oObject, oMethod:Name, args)
                RETURN
            ENDIF
            // Send() does not see a PROTECTED method
            VAR aParams := oMethod:GetParameters()
            VAR aValues := OBJECT[]{aParams:Length}
            IF aParams:Length == 1 .AND. aParams[__ARRAYBASE__]:ParameterType == TYPEOF(USUAL[])
                aValues[__ARRAYBASE__] := args
            ELSE
                FOR VAR i := __ARRAYBASE__ TO aParams:Length-1+__ARRAYBASE__
                    VAR uValue := IIF(i < args:Length+__ARRAYBASE__, args[i], NIL)
                    aValues[i] := IIF(aParams[i]:ParameterType == TYPEOF(USUAL), (OBJECT) uValue, OOPHelpers.ValueConvert(uValue, aParams[i]:ParameterType))
                NEXT
            ENDIF
            TRY
                oMethod:Invoke(oObject, aValues)
            CATCH e AS TargetInvocationException WHEN e:InnerException != NULL
                System.Runtime.ExceptionServices.ExceptionDispatchInfo.Capture(e:InnerException):Throw()
            END TRY

        // PROCEDURE Click in the class handles the Click event: the properties vfpClick, vfpGotFocus etc. have the name of the method
        PRIVATE STATIC METHOD ConnectEvents(oObject AS OBJECT) AS VOID
            VAR oType := oObject:GetType()
            FOREACH oProp AS PropertyInfo IN oType:GetProperties()
                IF ! oProp:Name:StartsWith("vfp", StringComparison.Ordinal) .OR. oProp:PropertyType != TYPEOF(STRING) .OR. ! oProp:CanWrite
                    LOOP
                ENDIF
                VAR cEvent := oProp:Name:Substring(3)
                IF cEvent == "Init" .OR. cEvent == "Load"
                    LOOP    // see Created() and PropertiesSet()
                ENDIF
                VAR oMethod := FindMethod(oType, cEvent)
                IF oMethod != NULL .AND. String.IsNullOrEmpty((STRING) oProp:GetValue(oObject))
                    oProp:SetValue(oObject, oMethod:Name)
                ENDIF
            NEXT
            IF oType:GetProperty("vfpDestroy") == NULL .AND. oObject IS System.ComponentModel.IComponent VAR oComponent .AND. FindMethod(oType, "Destroy") != NULL
                // A form or timer
                oComponent:Disposed += {sender, e => CallMethod(oObject, "Destroy", USUAL[]{0}) }
            ENDIF

        // The object that is running the default code of its Refresh
        [ThreadStatic];
        PRIVATE STATIC _doDefault AS OBJECT

        /// <summary>DODEFAULT() in PROCEDURE Refresh: runs the code of the parent class, without calling the procedure again</summary>
        STATIC METHOD DoDefault(oObject AS OBJECT, oDefault AS Action) AS LOGIC
            VAR oSaved := _doDefault
            _doDefault := oObject
            TRY
                oDefault()
            FINALLY
                _doDefault := oSaved
            END TRY
            RETURN TRUE

        /// <summary>Is this object running the default code of its Refresh ?</summary>
        STATIC METHOD IsDoDefault(oObject AS OBJECT, cMethod AS STRING) AS LOGIC
            RETURN _doDefault != NULL .AND. Object.ReferenceEquals(_doDefault, oObject) .AND. String.Equals(cMethod, "Refresh", StringComparison.OrdinalIgnoreCase)

        // Finds a method in the classes of the program, not in the base classes of the runtime
        PRIVATE STATIC METHOD FindMethod(oType AS Type, cName AS STRING) AS MethodInfo
            DO WHILE oType != NULL .AND. oType:Namespace != "XSharp.VFP.UI" .AND. oType:Namespace != "XSharp.VFP"
                FOREACH oMethod AS MethodInfo IN oType:GetMethods(BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.DeclaredOnly)
                    IF String.Equals(oMethod:Name, cName, StringComparison.OrdinalIgnoreCase)
                        RETURN oMethod
                    ENDIF
                NEXT
                oType := oType:BaseType
            ENDDO
            RETURN NULL
    END CLASS
END NAMESPACE
