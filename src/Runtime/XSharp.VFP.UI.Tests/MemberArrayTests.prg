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

    // Buttons(n), Columns(n), Pages(n) and Controls(n) on objects with a type that is only known at run time.
    // The expected values come from VFP 9: the first element is 1
    CLASS MemberArrayTests

        [Theory, Trait("Category", "MemberArrays")];
        [InlineData( "OptionGroup", "Option" )];
        [InlineData( "CommandGroup", "Command" )];
        METHOD Buttons( cClass AS STRING, cPrefix AS STRING ) AS VOID
            LOCAL uGroup := CreateObject( cClass ) AS USUAL
            uGroup:ButtonCount := 3
            FOR VAR i := 1 TO 3
                Assert.Equal( cPrefix + i:ToString(), (STRING) uGroup.Buttons(i).Name )
                Assert.Equal( cPrefix + i:ToString(), (STRING) uGroup.Buttons[i].Name )
            NEXT
            uGroup.Buttons(2).Caption := "Changed"
            Assert.Equal( "Changed", (STRING) uGroup.Buttons(2).Caption )
            Assert.ThrowsAny<System.Exception>( { => uGroup.Buttons(4).Name } )
            Assert.ThrowsAny<System.Exception>( { => uGroup.Buttons(0).Name } )
        END METHOD

        [Fact, Trait("Category", "MemberArrays")];
        METHOD ThroughTheForm() AS VOID
            LOCAL uForm := NewForm() AS USUAL
            Assert.Equal( "Option2", (STRING) uForm.og.Buttons(2).Name )
            Assert.Equal( "Command1", (STRING) uForm.cg.Buttons(1).Name )
            Assert.Equal( "Page2", (STRING) uForm.pf.Pages(2).Name )
            Assert.Equal( 0, (INT) uForm.gr.Columns(1).Index )
            Assert.Equal( 1, (INT) uForm.gr.Columns(2).Index )
        END METHOD

        // FOR i = 1 TO oForm.ControlCount / oForm.Controls(i)
        [Fact, Trait("Category", "MemberArrays")];
        METHOD LoopOverTheControls() AS VOID
            LOCAL uForm := NewForm() AS USUAL
            VAR cNames := ""
            Assert.Equal( 4, (INT) uForm.ControlCount )
            FOR VAR i := 1 TO (INT) uForm.ControlCount
                cNames += (STRING) uForm.Controls(i).Name + " "
            NEXT
            Assert.Equal( "OG CG GR PF ", cNames )
            uForm.pf.Pages(2).AddObject( "tx", "TextBox" )
            Assert.Equal( 1, (INT) uForm.pf.Pages(2).ControlCount )
            Assert.Equal( "TX", (STRING) uForm.pf.Pages(2).Controls(1).Name )
        END METHOD

        PRIVATE STATIC METHOD NewForm() AS USUAL
            LOCAL uForm := CreateObject( "Form" ) AS USUAL
            uForm:AddObject( "og", "OptionGroup" )
            uForm:AddObject( "cg", "CommandGroup" )
            uForm:AddObject( "gr", "Grid" )
            uForm:AddObject( "pf", "PageFrame" )
            uForm.og.ButtonCount := 3
            uForm.cg.ButtonCount := 2
            uForm.gr.ColumnCount := 2
            uForm.pf.PageCount := 2
            RETURN uForm
    END CLASS
END NAMESPACE
