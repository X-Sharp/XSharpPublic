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

    // oPageFrame.Page2, oOptionGroup.Option2 and oCommandGroup.Command2, with a type that is only known at run time.
    // The expected values come from VFP 9
    CLASS NamedMemberTests

        [Theory, Trait("Category", "NamedMembers")];
        [InlineData( "PageFrame", "PageCount", "Page" )];
        [InlineData( "OptionGroup", "ButtonCount", "Option" )];
        [InlineData( "CommandGroup", "ButtonCount", "Command" )];
        METHOD ByName( cClass AS STRING, cCount AS STRING, cPrefix AS STRING ) AS VOID
            LOCAL uObject := CreateObject( cClass ) AS USUAL
            IVarPut( uObject, cCount, 3 )
            LOCAL uMember := IVarGet( uObject, cPrefix + "2" ) AS USUAL
            Assert.Equal( cPrefix + "2", (STRING) uMember.Name )
            Assert.Equal( cPrefix + "2", (STRING) uMember.Caption )
            Assert.True( (LOGIC) PemStatus( uObject, cPrefix + "3", 5 ) )
            Assert.False( (LOGIC) PemStatus( uObject, cPrefix + "4", 5 ) )
            Assert.ThrowsAny<Exception>( { => IVarGet( uObject, cPrefix + "4" ) } )
            // another name
            uMember.Name := "myName"
            Assert.Equal( "myName", (STRING) uObject.MyName.Name )
            Assert.ThrowsAny<Exception>( { => IVarGet( uObject, cPrefix + "2" ) } )
            // and now this name is free for a new one
            IVarPut( uObject, cCount, 4 )
            uMember := IVarGet( uObject, cPrefix + "2" )
            Assert.Equal( cPrefix + "2", (STRING) uMember.Caption )
        END METHOD

        // oForm.pf.Page2.tx
        [Fact, Trait("Category", "NamedMembers")];
        METHOD ObjectOnAPage() AS VOID
            LOCAL uForm := CreateObject( "Form" ) AS USUAL
            uForm:AddObject( "pf", "PageFrame" )
            uForm.pf.PageCount := 2
            uForm.pf.Page2:AddObject( "tx", "TextBox" )
            Assert.Equal( "TX", (STRING) uForm.pf.Page2.tx.Name )
            uForm.pf.ActivePage := 2
            Assert.Equal( 2, (INT) uForm.pf.ActivePage )
        END METHOD

        [Fact, Trait("Category", "NamedMembers")];
        METHOD PropertiesOfTheGroup() AS VOID
            LOCAL uGroup := CreateObject( "OptionGroup" ) AS USUAL
            uGroup.ButtonCount := 3
            uGroup.Value := 2
            Assert.Equal( 2, (INT) uGroup.Value )
            Assert.True( (LOGIC) uGroup.Option2.Checked )
            uGroup.Option1.Caption := "First"
            Assert.Equal( "First", (STRING) uGroup.Buttons(1).Caption )
            Assert.True( (LOGIC) PemStatus( uGroup, "Value", 5 ) )
        END METHOD

        [Fact, Trait("Category", "NamedMembers")];
        METHOD PemStatusOfColumns() AS VOID
            LOCAL uGrid := CreateObject( "Grid" ) AS USUAL
            Assert.False( (LOGIC) PemStatus( uGrid, "Column1", 5 ) )
            uGrid.ColumnCount := 2
            Assert.True( (LOGIC) PemStatus( uGrid, "Column2", 5 ) )
            Assert.True( (LOGIC) PemStatus( uGrid.Column1, "Header1", 5 ) )
        END METHOD
    END CLASS
END NAMESPACE
