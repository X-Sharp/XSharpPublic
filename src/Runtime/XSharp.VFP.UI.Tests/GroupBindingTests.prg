//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.IO
USING System.Threading
USING XUnit
USING XSharp.VFP
USING XSharp.VFP.UI

BEGIN NAMESPACE XSharp.VFP.UI.Tests

    // Shows a form with one control that is bound to a table with 3 records, and runs a test:
    // N = 12.5, 99, 0   I = 3, 1, 0   CH = "Two", "One", ""
    INTERNAL STATIC CLASS BoundForm
        STATIC METHOD Run( oCreate AS Func<System.Windows.Forms.Control>, cControlSource AS STRING, oTest AS Action<XSharp.VFP.UI.Form, System.Windows.Forms.Control> ) AS VOID
            LOCAL oError := NULL AS Exception
            VAR oThread := Thread{ { =>
                TRY
                    DoRun( oCreate, cControlSource, oTest )
                CATCH e AS Exception
                    oError := e
                END TRY
            } }
            oThread:SetApartmentState( ApartmentState.STA )
            oThread:Start()
            oThread:Join()
            IF oError != NULL
                THROW Exception{ oError:ToString() }
            ENDIF

        PRIVATE STATIC METHOD DoRun( oCreate AS Func<System.Windows.Forms.Control>, cControlSource AS STRING, oTest AS Action<XSharp.VFP.UI.Form, System.Windows.Forms.Control> ) AS VOID
            VAR cFolder := Path.Combine( Path.GetTempPath(), "XSharpBoundForm" + Guid.NewGuid():ToString( "N" ) )
            System.IO.Directory.CreateDirectory( cFolder )
            VAR cFile := Path.Combine( cFolder, "bindtest.dbf" )
            TRY
                XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
                XSharp.RuntimeState.Deleted := FALSE
                DbCreate( cFile, { { "N", "N", 8, 2 }, { "I", "I", 4, 0 }, { "CH", "C", 10, 0 } }, "DBFVFP" )
                DbUseArea( TRUE, "DBFVFP", cFile, "BINDTEST", FALSE, FALSE )
                DbAppend()
                FieldPut( 1, 12.5 )
                FieldPut( 2, 3 )
                FieldPut( 3, "Two" )
                DbAppend()
                FieldPut( 1, 99 )
                FieldPut( 2, 1 )
                FieldPut( 3, "One" )
                DbAppend()
                DbCloseArea()
                VAR oForm := XSharp.VFP.UI.Form{}
                oForm:ShowInTaskbar := FALSE
                oForm:StartPosition := System.Windows.Forms.FormStartPosition.Manual
                oForm:Location := System.Drawing.Point{ -5000, -5000 }
                VAR oControl := oCreate()
                oForm:Controls:Add( oControl )
                IF cControlSource != ""
                    IVarPut( oControl, "ControlSource", cControlSource )
                ENDIF
                oForm:DataEnvironment := DataEnvironment{}
                VAR oCursor := DbCursor{}
                oCursor:Alias := "BINDTEST"
                oCursor:CursorSource := cFile
                oCursor:Exclusive := TRUE
                oForm:DataEnvironment:Cursors:Add( oCursor )
                oForm:DataEnvironment:Init()
                oForm:DoBindings()
                DbGoTop()
                oForm:Show()
                System.Windows.Forms.Application.DoEvents()
                TRY
                    oTest( oForm, oControl )
                FINALLY
                    oForm:Dispose()
                END TRY
            FINALLY
                DbCloseAll()
                System.IO.Directory.Delete( cFolder, TRUE )
            END TRY
    END CLASS

    // OptionGroup and CommandGroup. The expected values come from VFP 9
    CLASS GroupBindingTests

        [Theory, Trait("Category", "Group")];
        [InlineData( 3, 3 )];
        [InlineData( 0, 0 )];
        [InlineData( 9, 0 )];
        [InlineData( -1, 0 )];
        METHOD OptionGroupNumber( nValue AS INT, nExpected AS INT ) AS VOID
            VAR oGroup := NewOptionGroup()
            oGroup:Value := 1
            oGroup:Value := nValue
            Assert.True( IsNumeric( oGroup:Value ) )
            Assert.Equal( nExpected, (INT) oGroup:Value )
            FOR VAR i := 1 TO 3
                Assert.Equal( i == nExpected, oGroup:Buttons[ i ]:Checked )
            NEXT
        END METHOD

        [Theory, Trait("Category", "Group")];
        [InlineData( "One", "One" )];
        [InlineData( "Three", "Three" )];
        [InlineData( "three", "" )];
        [InlineData( "xx", "" )];
        [InlineData( "", "" )];
        METHOD OptionGroupCaption( cValue AS STRING, cExpected AS STRING ) AS VOID
            VAR oGroup := NewOptionGroup()
            oGroup:Value := 1
            oGroup:Value := cValue
            Assert.True( IsString( oGroup:Value ) )
            Assert.Equal( cExpected, (STRING) oGroup:Value )
        END METHOD

        [Fact, Trait("Category", "Group")];
        METHOD CommandGroupValue() AS VOID
            VAR oGroup := NewCommandGroup()
            Assert.Equal( 0, (INT) oGroup:Value )
            oGroup:Value := 3
            Assert.Equal( 3, (INT) oGroup:Value )
            // no such button: the first one
            oGroup:Value := 9
            Assert.Equal( 1, (INT) oGroup:Value )
            oGroup:Value := "Three"
            Assert.Equal( "Three", (STRING) oGroup:Value )
            oGroup:Value := "xx"
            Assert.Equal( "One", (STRING) oGroup:Value )
        END METHOD

        [Fact, Trait("Category", "Group")];
        METHOD OptionGroupNumericField() AS VOID
            BoundForm.Run( { => NewOptionGroup() }, "BINDTEST.I", { oForm, oControl =>
                VAR oGroup := (OptionGroup) oControl
                Assert.Equal( 3, (INT) oGroup:Value )
                Assert.True( oGroup:Buttons[ 3 ]:Checked )
                oGroup:Buttons[ 2 ]:PerformClick()
                Assert.Equal( 2, (INT) FieldGet( 2 ) )
                oGroup:Value := 1
                Assert.Equal( 1, (INT) FieldGet( 2 ) )
                oGroup:Value := 3
                DbSkip( 1 )
                oForm:Refresh()
                Assert.Equal( 1, (INT) oGroup:Value )
                DbSkip( 1 )
                oForm:Refresh()
                Assert.Equal( 0, (INT) oGroup:Value )
                Assert.False( oGroup:Buttons[ 1 ]:Checked )
                // showing the records did not change them
                Assert.Equal( 0, (INT) FieldGet( 2 ) )
                DbGoTop()
                Assert.Equal( 3, (INT) FieldGet( 2 ) )
            } )
        END METHOD

        [Fact, Trait("Category", "Group")];
        METHOD OptionGroupCharacterField() AS VOID
            BoundForm.Run( { => NewOptionGroup() }, "BINDTEST.CH", { oForm, oControl =>
                VAR oGroup := (OptionGroup) oControl
                Assert.Equal( "Two", (STRING) oGroup:Value )
                Assert.True( oGroup:Buttons[ 2 ]:Checked )
                oGroup:Buttons[ 3 ]:PerformClick()
                Assert.Equal( "Three", Trim( (STRING) FieldGet( 3 ) ) )
                DbSkip( 1 )
                oForm:Refresh()
                Assert.Equal( "One", (STRING) oGroup:Value )
                DbSkip( 1 )
                oForm:Refresh()
                Assert.Equal( "", (STRING) oGroup:Value )
                oGroup:Buttons[ 2 ]:PerformClick()
                Assert.Equal( "Two", Trim( (STRING) FieldGet( 3 ) ) )
            } )
        END METHOD

        [Fact, Trait("Category", "Group")];
        METHOD CommandGroupFields() AS VOID
            BoundForm.Run( { => NewCommandGroup() }, "BINDTEST.I", { oForm, oControl =>
                VAR oGroup := (CommandGroup) oControl
                Assert.Equal( 3, (INT) oGroup:Value )
                oGroup:Buttons[ 2 ]:PerformClick()
                Assert.Equal( 2, (INT) FieldGet( 2 ) )
                oGroup:ControlSource := "BINDTEST.CH"
                Assert.Equal( "Two", (STRING) oGroup:Value )
                oGroup:Buttons[ 1 ]:PerformClick()
                Assert.Equal( "One", Trim( (STRING) FieldGet( 3 ) ) )
                Assert.Equal( 2, (INT) FieldGet( 2 ) )
            } )
        END METHOD

        // Windows Forms selects a radio button when it gets the focus. VFP does not: showing a form must not change the field
        [Fact, Trait("Category", "Group")];
        METHOD FocusDoesNotSelect() AS VOID
            BoundForm.Run( { => NewOptionGroup() }, "", { oForm, oControl =>
                VAR oGroup := (OptionGroup) oControl
                Assert.Equal( 0, (INT) oGroup:Value )
                DbGoBottom()
                oGroup:ControlSource := "BINDTEST.I"
                oGroup:Buttons[ 1 ]:Focus()
                oGroup:Buttons[ 2 ]:Focus()
                Assert.Equal( 0, (INT) oGroup:Value )
                Assert.Equal( 0, (INT) FieldGet( 2 ) )
                oGroup:Buttons[ 2 ]:PerformClick()
                Assert.Equal( 2, (INT) FieldGet( 2 ) )
            } )
        END METHOD

        [Fact, Trait("Category", "Group")];
        METHOD Events() AS VOID
            BoundForm.Run( { => EventGroup{} }, "", { oForm, oControl =>
                VAR oGroup := (EventGroup) oControl
                oGroup:Value := 2
                Assert.Equal( "Programmatic ", oGroup:cEvents )
                oGroup:cEvents := ""
                oGroup:Buttons[ 3 ]:PerformClick()
                Assert.Equal( "Change ", oGroup:cEvents )
            } )
        END METHOD

        PRIVATE STATIC METHOD NewOptionGroup() AS OptionGroup
            VAR oGroup := OptionGroup{}
            oGroup:ButtonCount := 3
            oGroup:Buttons[ 1 ]:Caption := "One"
            oGroup:Buttons[ 2 ]:Caption := "Two"
            oGroup:Buttons[ 3 ]:Caption := "T\<hree"
            RETURN oGroup

        PRIVATE STATIC METHOD NewCommandGroup() AS CommandGroup
            VAR oGroup := CommandGroup{}
            oGroup:ButtonCount := 3
            oGroup:Buttons[ 1 ]:Caption := "One"
            oGroup:Buttons[ 2 ]:Caption := "Two"
            oGroup:Buttons[ 3 ]:Caption := "T\<hree"
            RETURN oGroup
    END CLASS

    CLASS EventGroup INHERIT OptionGroup
        PUBLIC cEvents := "" AS STRING
        CONSTRUCTOR()
            SUPER()
            SELF:ButtonCount := 3
            SELF:vfpInteractiveChange := "MyChange"
            SELF:vfpProgrammaticChange := "MyProgrammatic"
            RETURN
        METHOD MyChange() AS VOID STRICT
            SELF:cEvents += "Change "
        METHOD MyProgrammatic() AS VOID STRICT
            SELF:cEvents += "Programmatic "
    END CLASS
END NAMESPACE
