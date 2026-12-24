//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XUnit
USING XSharp.VFP
USING XSharp.VFP.UI

BEGIN NAMESPACE XSharp.VFP.UI.Tests

    // The expected values come from VFP 9
    CLASS SpinnerTests

        [Fact, Trait("Category", "Spinner")];
        METHOD ValueDecimals() AS VOID
            LOCAL oSpinner := XSharp.VFP.UI.Spinner{} AS XSharp.VFP.UI.Spinner
            Assert.Equal( 0, DecimalsOf( oSpinner:Value ) )
            oSpinner:Value := 7
            SameNumber( 7.0, oSpinner:Value )
            Assert.Equal( 0, DecimalsOf( oSpinner:Value ) )
            oSpinner:Value := 1.5
            SameNumber( 1.5, oSpinner:Value )
            Assert.Equal( 1, DecimalsOf( oSpinner:Value ) )
            oSpinner:Value := 12.25
            SameNumber( 12.25, oSpinner:Value )
            Assert.Equal( 2, DecimalsOf( oSpinner:Value ) )
            oSpinner:Value := $5.5
            SameNumber( 5.5, oSpinner:Value )
        END METHOD

        [Fact, Trait("Category", "Spinner")];
        METHOD LimitsForTheArrows() AS VOID
            LOCAL oSpinner := XSharp.VFP.UI.Spinner{} AS XSharp.VFP.UI.Spinner
            oSpinner:SpinnerHighValue := 10
            oSpinner:SpinnerLowValue := 2
            Assert.Equal( 10, (INT) oSpinner:SpinnerHighValue )
            Assert.Equal( 2, (INT) oSpinner:SpinnerLowValue )
            Assert.Equal( 0, (INT) oSpinner:Value )
            oSpinner:Value := 9
            oSpinner:UpButton()
            Assert.Equal( 10, (INT) oSpinner:Value )
            oSpinner:UpButton()
            Assert.Equal( 10, (INT) oSpinner:Value )
            oSpinner:Value := 3
            oSpinner:DownButton()
            oSpinner:DownButton()
            Assert.Equal( 2, (INT) oSpinner:Value )
            // The value itself has no limits. An arrow does not move it further away
            oSpinner:Value := 50
            oSpinner:UpButton()
            Assert.Equal( 50, (INT) oSpinner:Value )
        END METHOD

        [Fact, Trait("Category", "Spinner")];
        METHOD ControlSourceBeforeLoad() AS VOID
            RunWithForm( "BINDTEST.N", { oForm, oSpinner =>
                Assert.Equal( "BINDTEST.N", oSpinner:ControlSource )
                SameNumber( 12.5, oSpinner:Value )
                // the field changes immediately
                oSpinner:Value := 44
                SameNumber( 44.0, FieldGet( 1 ) )
                oSpinner:UpButton()
                SameNumber( 45.0, FieldGet( 1 ) )
                // the control follows the record after a Refresh
                DbSkip( 1 )
                oForm:Refresh()
                SameNumber( 99.0, oSpinner:Value )
                Assert.Equal( 2, (INT) RecNo() )
                DbGoTop()
                SameNumber( 45.0, FieldGet( 1 ) )
            } )
        END METHOD

        [Fact, Trait("Category", "Spinner")];
        METHOD ControlSourceAfterLoad() AS VOID
            RunWithForm( "", { oForm, oSpinner =>
                Assert.Equal( 0, (INT) oSpinner:Value )
                oSpinner:ControlSource := "BINDTEST.N"
                SameNumber( 12.5, oSpinner:Value )
                // another field
                oSpinner:ControlSource := "BINDTEST.I"
                Assert.Equal( 3, (INT) oSpinner:Value )
                SameNumber( 12.5, FieldGet( 1 ) )
                oSpinner:Value := 8
                Assert.Equal( 8, (INT) FieldGet( 2 ) )
                // no field: the value stays, the field does not change any more
                oSpinner:ControlSource := ""
                Assert.Equal( 8, (INT) oSpinner:Value )
                oSpinner:Value := 77
                Assert.Equal( 8, (INT) FieldGet( 2 ) )
            } )
        END METHOD

        // All the controls that can be bound have the property, and it can be assigned more than once
        [Theory, Trait("Category", "Spinner")];
        [InlineData( "TextBox" )];
        [InlineData( "EditBox" )];
        [InlineData( "CheckBox" )];
        [InlineData( "ComboBox" )];
        [InlineData( "ListBox" )];
        [InlineData( "Spinner" )];
        [InlineData( "OptionGroup" )];
        [InlineData( "CommandGroup" )];
        METHOD ControlSourceProperty( cClass AS STRING ) AS VOID
            LOCAL oControl := CreateObject( cClass ) AS OBJECT
            IVarPut( oControl, "ControlSource", "a.b" )
            IVarPut( oControl, "ControlSource", "a.c" )
            Assert.Equal( "a.c", (STRING) IVarGet( oControl, "ControlSource" ) )
        END METHOD

        PRIVATE STATIC METHOD SameNumber( nExpected AS REAL8, uValue AS USUAL ) AS VOID
            Assert.Equal( nExpected, (REAL8) uValue, 6 )

        PRIVATE STATIC METHOD DecimalsOf( uValue AS USUAL ) AS INT
            RETURN ((FLOAT) uValue):Decimals

        PRIVATE STATIC METHOD RunWithForm( cControlSource AS STRING, oTest AS Action<XSharp.VFP.UI.Form, XSharp.VFP.UI.Spinner> ) AS VOID
            BoundForm.Run( { => XSharp.VFP.UI.Spinner{} }, cControlSource, { oForm, oControl => oTest( oForm, (XSharp.VFP.UI.Spinner) oControl ) } )
    END CLASS
END NAMESPACE
