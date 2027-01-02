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

    // DEFINE CLASS .. AS Form, CommandButton etc. The expected values were recorded in VFP 9
    CLASS DefineClassTests

        STATIC PROPERTY Log AS STRING AUTO

        // The properties, Load, the objects of the parent class, the own objects, and Init
        [Fact, Trait("Category", "DefineClass")];
        METHOD FormOrder() AS VOID
            Log := ""
            VAR oForm := DcSubForm{ 3, 4 }
            Assert.Equal( "[Load sub][Btn.Init b1cap 77 B1][Btn.Init btB 77 B2][Form.Init sub 3 4 2]", Log )
            Assert.Equal( 300, oForm:Width )
            oForm:Dispose()
            Assert.EndsWith( "[Form.Destroy]", Log )
        END METHOD

        [Fact, Trait("Category", "DefineClass")];
        METHOD ButtonInit() AS VOID
            Log := ""
            LOCAL oButton AS USUAL
            oButton := CreateObject( "DcButton", 9 )
            Assert.Equal( "[Btn.Init btA 77 Dcbutton]", Log )
            Assert.Equal( "Dcbutton", (STRING) oButton:Class )
            Assert.Equal( "Commandbutton", (STRING) oButton:BaseClass )
        END METHOD

        // PROCEDURE Click handles the event, DODEFAULT() calls the parent class and never the procedure itself
        [Fact, Trait("Category", "DefineClass")];
        METHOD Events() AS VOID
            VAR oButton := DcSubButton{}
            Log := ""
            ((System.Windows.Forms.Button) oButton):PerformClick()
            Assert.Equal( "[Sub.Click][Btn.Click]", Log )
        END METHOD

        [Fact, Trait("Category", "DefineClass")];
        METHOD RefreshDoDefault() AS VOID
            VAR oContainer := DcContainer{}
            Log := ""
            oContainer:Refresh()
            Assert.Equal( "[Refresh]", Log )
        END METHOD

        [Fact, Trait("Category", "DefineClass")];
        METHOD AddObjectArguments() AS VOID
            VAR oForm := Form{}
            Log := ""
            oForm:AddObject( "bb", "DcArgButton", 12 )
            Assert.Equal( "[Arg.Init BB 12]", Log )
        END METHOD

        [Fact, Trait("Category", "DefineClass")];
        METHOD GridProperties() AS VOID
            VAR oGrid := DcGrid{}
            Assert.Equal( 30, oGrid:RowHeight )
            Assert.Equal( 2, oGrid:ColumnCount )
        END METHOD

        // Every base class can add a property
        [Theory, Trait("Category", "DefineClass")];
        [InlineData("CheckBox")];
        [InlineData("ComboBox")];
        [InlineData("CommandButton")];
        [InlineData("Container")];
        [InlineData("EditBox")];
        [InlineData("Header")];
        [InlineData("Image")];
        [InlineData("Label")];
        [InlineData("Line")];
        [InlineData("ListBox")];
        [InlineData("OptionButton")];
        [InlineData("Separator")];
        [InlineData("Shape")];
        [InlineData("Spinner")];
        [InlineData("TextBox")];
        [InlineData("Timer")];
        METHOD AddProperty( cClass AS STRING ) AS VOID
            LOCAL oObject AS USUAL
            oObject := CreateObject( cClass )
            Send( oObject, "AddProperty", "zz", 12 )
            Assert.Equal( 12, (INT) IVarGet( oObject, "zz" ) )
        END METHOD

    END CLASS

END NAMESPACE

DEFINE CLASS DcButton AS CommandButton
    Caption = "btA"
    Width = 77
    PROCEDURE Init
        XSharp.VFP.UI.Tests.DefineClassTests.Log += "[Btn.Init " + THIS.Caption + " " + THIS.Width.ToString() + " " + THIS.Name + "]"
        RETURN .T.
    ENDPROC
    PROCEDURE Click
        XSharp.VFP.UI.Tests.DefineClassTests.Log += "[Btn.Click]"
        DODEFAULT()
        RETURN .T.
    ENDPROC
ENDDEFINE

DEFINE CLASS DcSubButton AS DcButton
    Caption = "btB"
    PROCEDURE Click
        XSharp.VFP.UI.Tests.DefineClassTests.Log += "[Sub.Click]"
        DODEFAULT()
        RETURN .T.
    ENDPROC
ENDDEFINE

DEFINE CLASS DcArgButton AS CommandButton
    PROCEDURE Init
    LPARAMETERS uArg
        XSharp.VFP.UI.Tests.DefineClassTests.Log += "[Arg.Init " + THIS.Name + " " + uArg.ToString() + "]"
        RETURN .T.
    ENDPROC
ENDDEFINE

DEFINE CLASS DcContainer AS Container
    PROCEDURE Refresh
        XSharp.VFP.UI.Tests.DefineClassTests.Log += "[Refresh]"
        DODEFAULT()
        RETURN .T.
    ENDPROC
ENDDEFINE

DEFINE CLASS DcGrid AS Grid
    RowHeight = 30
    ColumnCount = 2
ENDDEFINE

DEFINE CLASS DcForm AS Form
    Caption = "form"
    Width = 300
    ADD OBJECT b1 AS DcButton WITH Caption = "b1cap", Top = 5
    PROCEDURE Load
        XSharp.VFP.UI.Tests.DefineClassTests.Log += "[Load " + THIS.Caption + "]"
        RETURN .T.
    ENDPROC
    PROCEDURE Init
    LPARAMETERS u1, u2
        XSharp.VFP.UI.Tests.DefineClassTests.Log += "[Form.Init " + THIS.Caption + " " + u1.ToString() + " " + u2.ToString() + " " + THIS.ControlCount.ToString() + "]"
        RETURN .T.
    ENDPROC
    PROCEDURE Destroy
        XSharp.VFP.UI.Tests.DefineClassTests.Log += "[Form.Destroy]"
        RETURN .T.
    ENDPROC
ENDDEFINE

DEFINE CLASS DcSubForm AS DcForm
    Caption = "sub"
    ADD OBJECT b2 AS DcSubButton
ENDDEFINE
