//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
// BINDEVENT(), UNBINDEVENTS(), RAISEEVENT(), AEVENTS(). Expected values from VFP 9.
//
USING System
USING System.Collections.Generic
USING XUnit

BEGIN NAMESPACE XSharp.VFP.Tests

    CLASS EventBindingTests
        STATIC CONSTRUCTOR
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro

        [Fact, Trait("Category", "EventBinding")];
        METHOD BindRaiseAndListTest() AS VOID
            VAR log := List<STRING>{}
            VAR oS  := BindSource{ log }
            VAR oH  := BindHandler{ log, "H1" }
            VAR oH2 := BindHandler{ log, "H2" }
            TRY
                // the number of bindings of that event
                Assert.Equal( 1, BINDEVENT( oS, "DoIt", oH, "OnDoIt" ) )
                Assert.Equal( 2, BINDEVENT( oS, "DoIt", oH2, "OnDoIt", 1 ) )
                Assert.Equal( 1, BINDEVENT( oS, "Other", oH, "OnDoIt" ) )
                // flags 0 before the event, 1 after it; AEVENTS( a, 0 ) type 1 = RAISEEVENT
                Assert.True( RaiseEvent( oS, "DoIt", 7 ) )
                Assert.Equal( "H1.OnDoIt 7 DOIT 1|Src.DoIt 7|H2.OnDoIt 7 DOIT 1", String.Join( "|", log ) )
                // AEVENTS( a, oSource ): [.F., handler, event, delegate, flags]
                LOCAL a := __FoxArray{1} AS __FoxArray
                Assert.Equal( 3, AEVENTS( a, oS ) )
                Assert.Equal( 5L, (LONG) ALen( a, 2 ) )
                Assert.False( (LOGIC) a[1, 1] )
                Assert.True( a[1, 2] == oH )
                Assert.Equal( "DOIT", (STRING) a[1, 3] )
                Assert.Equal( "ONDOIT", (STRING) a[1, 4] )
                Assert.Equal( 0, (INT) a[1, 5] )
                Assert.Equal( 1, (INT) a[2, 5] )
                Assert.Equal( "OTHER", (STRING) a[3, 3] )
                // AEVENTS( a, oHandler ): [.T., source, ...]
                Assert.Equal( 2, AEVENTS( a, oH ) )
                Assert.True( (LOGIC) a[1, 1] )
                Assert.True( a[1, 2] == oS )
                // outside a delegate
                Assert.Equal( 0, AEVENTS( a, 0 ) )
                // the number removed
                Assert.Equal( 1, UNBINDEVENTS( oS, "DoIt", oH, "OnDoIt" ) )
                Assert.Equal( 1, UNBINDEVENTS( oH ) )
                Assert.Equal( 1, UNBINDEVENTS( oS ) )
                log:Clear()
                RaiseEvent( oS, "DoIt", 1 )
                Assert.Equal( "Src.DoIt 1", String.Join( "|", log ) )
            FINALLY
                UNBINDEVENTS( oS )
            END TRY

        [Fact, Trait("Category", "EventBinding")];
        METHOD NetEventFiresBindingTest() AS VOID
            // a source with a .NET event of that name: the binding fires when .NET raises it (type 2)
            VAR log := List<STRING>{}
            VAR oS  := BindSource{ log }
            VAR oH  := BindHandler{ log, "H1" }
            TRY
                Assert.Equal( 1, BINDEVENT( oS, "changed", oH, "OnDoIt" ) )
                oS:FireChanged()
                Assert.Equal( "H1.OnDoIt  CHANGED 2", String.Join( "|", log ) )
                Assert.Equal( 1, UNBINDEVENTS( oS, "Changed" ) )
                log:Clear()
                oS:FireChanged()
                Assert.Equal( 0, log:Count )
            FINALLY
                UNBINDEVENTS( oS )
            END TRY

    END CLASS

    CLASS BindSource
        PRIVATE _log AS List<STRING>
        PUBLIC EVENT Changed AS EventHandler
        CONSTRUCTOR( log AS List<STRING> )
            _log := log
        METHOD DoIt( p := NIL AS USUAL ) AS USUAL
            _log:Add( "Src.DoIt " + AsString( p ) )
            RETURN 42
        METHOD Other() AS VOID
            RETURN
        METHOD FireChanged() AS VOID
            IF SELF:Changed != NULL
                SELF:Changed( SELF, EventArgs.Empty )
            ENDIF
    END CLASS

    CLASS BindHandler
        PRIVATE _log AS List<STRING>
        PRIVATE _name AS STRING
        CONSTRUCTOR( log AS List<STRING>, name AS STRING )
            _log := log
            _name := name
        METHOD OnDoIt( p := NIL AS USUAL ) AS USUAL
            LOCAL a := __FoxArray{1} AS __FoxArray
            LOCAL cEvent := "" AS STRING
            IF AEVENTS( a, 0 ) == 3
                cEvent := (STRING) a[2] + " " + AsString( a[3] )
            ENDIF
            _log:Add( _name + ".OnDoIt " + iif( IsNil( p ), "", AsString( p ) ) + " " + cEvent )
            RETURN NIL
    END CLASS

END NAMESPACE
