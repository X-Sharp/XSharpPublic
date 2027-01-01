//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
// VFP event binding: BINDEVENT(), UNBINDEVENTS(), RAISEEVENT() and AEVENTS().
//
USING System
USING System.Collections.Generic
USING System.Reflection
USING XSharp.Internal

BEGIN NAMESPACE XSharp.VFP

    /// <summary>
    /// One BINDEVENT() binding: when the event (method) of the source runs, the delegate method of the handler runs too.
    /// </summary>
    INTERNAL CLASS VfpEventBinding
        INTERNAL PROPERTY Source        AS OBJECT AUTO
        INTERNAL PROPERTY EventName     AS STRING AUTO      // upper case, as AEVENTS() returns it
        INTERNAL PROPERTY Handler       AS OBJECT AUTO
        INTERNAL PROPERTY DelegateName  AS STRING AUTO      // upper case
        INTERNAL PROPERTY Flags         AS LONG AUTO        // 0 = before the event, 1 = after it (2, 3: same, only for RAISEEVENT and the event itself)
        // a .NET event of the source with this name is hooked, so the binding also fires when .NET raises it
        INTERNAL PROPERTY NetEvent      AS EventInfo AUTO
        INTERNAL PROPERTY NetHandler    AS System.Delegate AUTO

        INTERNAL PROPERTY RunsAfter AS LOGIC GET _AND( SELF:Flags, 1 ) != 0

        INTERNAL METHOD Fire( nType AS LONG, args AS USUAL[] ) AS VOID
            VfpEventBindings.Fire( SELF, nType, args )

        /// <summary>Called by the .NET event: the VFP event has no parameters.</summary>
        INTERNAL METHOD OnNetEvent( sender AS OBJECT, e AS EventArgs ) AS VOID
            SELF:Fire( 2, <USUAL>{} )
    END CLASS

    /// <summary>
    /// The table of BINDEVENT() bindings, shared by BINDEVENT(), UNBINDEVENTS(), RAISEEVENT() and AEVENTS().
    /// </summary>
    /// <remarks>
    /// A binding fires when RAISEEVENT() raises the event, and when the source has a .NET event of the same name
    /// (Click, Resize... of a control) that .NET raises. VFP also fires bindings when the method is called directly
    /// (oSource.Method()); that needs the caller (generated code or an engine) to go through <see cref="Raise"/>.
    /// </remarks>
    PUBLIC STATIC CLASS VfpEventBindings
        PRIVATE STATIC _bindings := List<VfpEventBinding>{} AS List<VfpEventBinding>
        PRIVATE STATIC _lock := OBJECT{} AS OBJECT
        // the events being raised, for AEVENTS( ArrayName, 0 ) inside a delegate
        [ThreadStatic];
        PRIVATE STATIC _current AS Stack<OBJECT[]>

        /// <summary>The bindings of <paramref name="oSource"/> for <paramref name="cEvent"/> (a copy).</summary>
        INTERNAL STATIC METHOD BindingsFor( oSource AS OBJECT, cEvent AS STRING ) AS List<VfpEventBinding>
            VAR result := List<VfpEventBinding>{}
            BEGIN LOCK _lock
                FOREACH VAR b IN _bindings
                    IF b:Source == oSource .AND. b:EventName == cEvent
                        result:Add( b )
                    ENDIF
                NEXT
            END LOCK
            RETURN result

        /// <summary>All bindings where <paramref name="oObject"/> is the source or the handler (a copy).</summary>
        INTERNAL STATIC METHOD Of( oObject AS OBJECT ) AS List<VfpEventBinding>
            VAR result := List<VfpEventBinding>{}
            BEGIN LOCK _lock
                FOREACH VAR b IN _bindings
                    IF b:Source == oObject .OR. b:Handler == oObject
                        result:Add( b )
                    ENDIF
                NEXT
            END LOCK
            RETURN result

        INTERNAL STATIC METHOD Add( oSource AS OBJECT, cEvent AS STRING, oHandler AS OBJECT, cDelegate AS STRING, nFlags AS LONG ) AS LONG
            BEGIN LOCK _lock
                FOREACH VAR b IN _bindings
                    IF b:Source == oSource .AND. b:EventName == cEvent .AND. b:Handler == oHandler .AND. b:DelegateName == cDelegate
                        b:Flags := nFlags     // binding the same pair again only changes the flags
                        RETURN CountFor( oSource, cEvent )
                    ENDIF
                NEXT
                VAR binding := VfpEventBinding{}{ Source := oSource, EventName := cEvent, Handler := oHandler, DelegateName := cDelegate, Flags := nFlags }
                HookNetEvent( binding )
                _bindings:Add( binding )
                RETURN CountFor( oSource, cEvent )
            END LOCK

        PRIVATE STATIC METHOD CountFor( oSource AS OBJECT, cEvent AS STRING ) AS LONG
            LOCAL nCount := 0 AS LONG
            FOREACH VAR b IN _bindings
                IF b:Source == oSource .AND. b:EventName == cEvent
                    nCount++
                ENDIF
            NEXT
            RETURN nCount

        INTERNAL STATIC METHOD Remove( match AS Predicate<VfpEventBinding> ) AS LONG
            LOCAL nCount := 0 AS LONG
            BEGIN LOCK _lock
                FOR VAR i := _bindings:Count - 1 DOWNTO 0
                    VAR b := _bindings[i]
                    IF match( b )
                        UnhookNetEvent( b )
                        _bindings:RemoveAt( i )
                        nCount++
                    ENDIF
                NEXT
            END LOCK
            RETURN nCount

        /// <summary>When the source has a .NET event with the binding's name, the binding fires when .NET raises it.</summary>
        PRIVATE STATIC METHOD HookNetEvent( binding AS VfpEventBinding ) AS VOID
            VAR evt := binding:Source:GetType():GetEvent( binding:EventName, BindingFlags.Public | BindingFlags.Instance | BindingFlags.IgnoreCase )
            IF evt == NULL .OR. evt:EventHandlerType == NULL
                RETURN
            ENDIF
            VAR mi := TypeOf( VfpEventBinding ):GetMethod( "OnNetEvent", BindingFlags.NonPublic | BindingFlags.Instance )
            // (OBJECT, EventArgs) fits every event whose delegate is (object sender, XxxEventArgs e)
            VAR handler := System.Delegate.CreateDelegate( evt:EventHandlerType, binding, mi, FALSE )
            IF handler != NULL
                evt:AddEventHandler( binding:Source, handler )
                binding:NetEvent := evt
                binding:NetHandler := handler
            ENDIF

        PRIVATE STATIC METHOD UnhookNetEvent( binding AS VfpEventBinding ) AS VOID
            IF binding:NetEvent != NULL .AND. binding:NetHandler != NULL
                binding:NetEvent:RemoveEventHandler( binding:Source, binding:NetHandler )
                binding:NetEvent := NULL
                binding:NetHandler := NULL
            ENDIF

        /// <summary>Calls the delegate of one binding, with the event on the AEVENTS( ArrayName, 0 ) stack.</summary>
        INTERNAL STATIC METHOD Fire( binding AS VfpEventBinding, nType AS LONG, args AS USUAL[] ) AS VOID
            IF _current == NULL
                _current := Stack<OBJECT[]>{}
            ENDIF
            _current:Push( <OBJECT>{ binding:Source, binding:EventName, nType } )
            TRY
                XSharp.RT.Functions.Send( binding:Handler, binding:DelegateName, args )
            FINALLY
                _current:Pop()
            END TRY

        /// <summary>The event being raised (source, event name, type) or NULL, for AEVENTS( ArrayName, 0 ).</summary>
        INTERNAL STATIC METHOD Current() AS OBJECT[]
            IF _current == NULL .OR. _current:Count == 0
                RETURN NULL
            ENDIF
            RETURN _current:Peek()

        /// <summary>
        /// Runs the event (method) <paramref name="cEvent"/> of <paramref name="oSource"/> with its bindings: the delegates
        /// bound "before" (flags 0, 2), the method, then the delegates bound "after" (flags 1, 3).
        /// <paramref name="nType"/> is what AEVENTS( ArrayName, 0 ) returns in the delegates: 1 = RAISEEVENT(), 2 = the event itself.
        /// For engines (like a report engine) that call VFP event methods: going through Raise() fires the bindings.
        /// </summary>
        /// <returns>The return value of the method.</returns>
        PUBLIC STATIC METHOD Raise( oSource AS OBJECT, cEvent AS STRING, nType AS LONG, args AS USUAL[] ) AS USUAL
            VAR bindings := BindingsFor( oSource, cEvent:ToUpperInvariant() )
            FOREACH VAR b IN bindings
                IF ! b:RunsAfter
                    b:Fire( nType, args )
                ENDIF
            NEXT
            LOCAL uResult := NIL AS USUAL
            IF IsMethod( oSource, cEvent )
                uResult := XSharp.RT.Functions.Send( oSource, cEvent, args )
            ENDIF
            FOREACH VAR b IN bindings
                IF b:RunsAfter
                    b:Fire( nType, args )
                ENDIF
            NEXT
            RETURN uResult

        /// <summary>Removes every binding (for tests).</summary>
        INTERNAL STATIC METHOD Clear() AS VOID
            Remove( { b => TRUE } )
    END CLASS

END NAMESPACE

/// <summary>
/// VFP BINDEVENT( oEventSource, cEvent, oEventHandler, cDelegate [, nFlags] ): the method cDelegate of oEventHandler runs
/// when the event cEvent of oEventSource runs (before it, or after it with nFlags 1).
/// </summary>
/// <returns>The number of bindings for that event of that source.</returns>
/// <remarks>The binding fires through RAISEEVENT(), and when the source has a .NET event of that name (Click...).
/// Binding to a Windows message (BINDEVENT( hWnd, nMessage, ... )) is not supported.</remarks>
[FoxProFunction("BINDEVENT", FoxFunctionCategory.ClassAndObject, FoxEngine.LanguageCore, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION BINDEVENT( oEventSource AS USUAL, cEvent AS USUAL, oEventHandler AS USUAL, cDelegate AS USUAL, nFlags := 0 AS USUAL ) AS LONG
    IF ! IsObject( oEventSource )
        THROW ArgumentException{ "BINDEVENT() to a Windows message is not supported", nameof( oEventSource ) }
    ENDIF
    IF ! IsObject( oEventHandler )
        THROW ArgumentException{ "The event handler must be an object", nameof( oEventHandler ) }
    ENDIF
    IF ! IsString( cEvent ) .OR. ! IsString( cDelegate )
        THROW ArgumentException{ "The event and the delegate must be names", nameof( cEvent ) }
    ENDIF
    LOCAL oSource := oEventSource AS OBJECT
    LOCAL oHandler := oEventHandler AS OBJECT
    LOCAL cDelegateName := ((STRING) cDelegate):Trim():ToUpperInvariant() AS STRING
    IF ! IsMethod( oHandler, cDelegateName )
        THROW ArgumentException{ "The delegate method " + cDelegateName + " does not exist", nameof( cDelegate ) }
    ENDIF
    RETURN VfpEventBindings.Add( oSource, ((STRING) cEvent):Trim():ToUpperInvariant(), oHandler, cDelegateName, ;
        iif( IsNumeric( nFlags ), (LONG) nFlags, 0 ) )

/// <summary>
/// VFP UNBINDEVENTS( oEventObject ) removes every binding where the object is the source or the handler;
/// UNBINDEVENTS( oEventSource, cEvent [, oEventHandler, cDelegate] ) removes the bindings of that event.
/// </summary>
/// <returns>The number of bindings removed.</returns>
[FoxProFunction("UNBINDEVENTS", FoxFunctionCategory.ClassAndObject, FoxEngine.LanguageCore, FoxFunctionStatus.Partial, FoxCriticality.High)];
FUNCTION UNBINDEVENTS( oEventObject AS USUAL, cEvent := NIL AS USUAL, oEventHandler := NIL AS USUAL, cDelegate := NIL AS USUAL ) AS LONG
    IF ! IsObject( oEventObject )
        RETURN 0
    ENDIF
    LOCAL oObject := oEventObject AS OBJECT
    IF ! IsString( cEvent )
        RETURN VfpEventBindings.Remove( { b => b:Source == oObject .OR. b:Handler == oObject } )
    ENDIF
    LOCAL cEventName := ((STRING) cEvent):Trim():ToUpperInvariant() AS STRING
    LOCAL oHandler := iif( IsObject( oEventHandler ), (OBJECT) oEventHandler, NULL ) AS OBJECT
    LOCAL cDelegateName := iif( IsString( cDelegate ), ((STRING) cDelegate):Trim():ToUpperInvariant(), NULL ) AS STRING
    RETURN VfpEventBindings.Remove( { b => b:Source == oObject .AND. b:EventName == cEventName ;
        .AND. ( oHandler == NULL .OR. b:Handler == oHandler ) ;
        .AND. ( cDelegateName == NULL .OR. b:DelegateName == cDelegateName ) } )

/// <summary>
/// VFP RAISEEVENT( oEventSource, cEvent [, eParm1...] ): runs the event (method) cEvent of oEventSource with its
/// BINDEVENT() bindings.
/// </summary>
/// <returns>.T.</returns>
/// <include file="VFPDocs.xml" path="Runtimefunctions/raiseevent/*" />
[FoxProFunction("RAISEEVENT", FoxFunctionCategory.ClassAndObject, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.High)];
FUNCTION RaiseEvent( oEventSource AS USUAL, cEvent AS USUAL, args PARAMS USUAL[] ) AS LOGIC
    IF ! IsObject( oEventSource ) .OR. ! IsString( cEvent )
        THROW ArgumentException{ "RAISEEVENT() needs an object and an event name", nameof( oEventSource ) }
    ENDIF
    VfpEventBindings.Raise( (OBJECT) oEventSource, ((STRING) cEvent):Trim(), 1, args )
    RETURN TRUE

/// <summary>
/// VFP AEVENTS( ArrayName, 0 ): inside a delegate, fills ArrayName with the event source, the event name and the
/// event type (1 = RAISEEVENT(), 2 = the event itself). AEVENTS( ArrayName, oObject ): one row per binding of the
/// object: [.T. when oObject is the handler, the other object, event, delegate, flags].
/// </summary>
/// <returns>The number of elements (0) or rows (oObject).</returns>
[FoxArrayInputParameter(1)];
[FoxProFunction("AEVENTS", FoxFunctionCategory.ClassAndObject, FoxEngine.LanguageCore, FoxFunctionStatus.Full, FoxCriticality.Medium)];
FUNCTION AEVENTS( ArrayName AS USUAL, uObject AS USUAL ) AS LONG
    IF ! ( ArrayName IS __FoxArray VAR aResult )
        THROW ArgumentException{ __VfpStr( VFPErrors.VFP_VARIABLE_NOT_ARRAY, nameof( ArrayName ) ) }
    ENDIF
    IF IsObject( uObject )
        LOCAL oObject := uObject AS OBJECT
        VAR bindings := VfpEventBindings.Of( oObject )
        IF bindings:Count == 0
            RETURN 0
        ENDIF
        aResult:ReDim( (DWORD) bindings:Count, 5 )
        FOR VAR i := 1 TO bindings:Count
            VAR b := bindings[i - 1]
            LOCAL lHandler := b:Handler == oObject .AND. b:Source != oObject AS LOGIC
            aResult[i, 1] := lHandler
            aResult[i, 2] := iif( lHandler, b:Source, b:Handler )
            aResult[i, 3] := b:EventName
            aResult[i, 4] := b:DelegateName
            aResult[i, 5] := b:Flags
        NEXT
        RETURN bindings:Count
    ENDIF
    VAR current := VfpEventBindings.Current()
    IF current == NULL
        RETURN 0
    ENDIF
    aResult:ReDim( 3 )
    aResult[1] := current[1]
    aResult[2] := current[2]
    aResult[3] := current[3]
    RETURN 3
