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

    CLASS AddPropertyTests

        STATIC PROPERTY Log AS STRING AUTO

        // In VFP all these classes have the method AddProperty()
        [Theory, Trait("Category", "AddProperty")];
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
            Assert.True( (LOGIC) oObject:AddProperty( "MyValue", 42 ) )
            Assert.Equal( 42, (LONG) oObject:MyValue )
            oObject:MyValue := "abc"
            Assert.Equal( "abc", (STRING) oObject:MyValue )
            Assert.True( (LOGIC) oObject:HasProperty( "MyValue" ) )
            Assert.True( (LOGIC) oObject:RemoveProperty( "MyValue" ) )
            Assert.False( (LOGIC) oObject:HasProperty( "MyValue" ) )
        END METHOD

        // AddObject() calls Init once, with the arguments, when the object already has its name
        [Fact, Trait("Category", "AddProperty")];
        METHOD AddObjectInit() AS VOID
            LOCAL uForm AS USUAL
            uForm := Form{}
            Log := ""
            uForm:AddObject( "cus", "ApCustom", "", 5 )
            Assert.Equal( "[Init CUS 5]", Log )
            uForm:Dispose()
        END METHOD

        // Without a parent Init is still called by the constructor
        [Fact, Trait("Category", "AddProperty")];
        METHOD CreateObjectInit() AS VOID
            LOCAL uObject AS USUAL
            Log := ""
            uObject := CreateObject( "ApCustom", "", 5 )
            Assert.Equal( "[Init Apcustom 5]", Log )
        END METHOD

    END CLASS
END NAMESPACE

DEFINE CLASS ApCustom AS Custom
    OVERRIDE PROCEDURE Init( cOle, nValue )
        XSharp.VFP.UI.Tests.AddPropertyTests.Log += "[Init " + SELF:Name + " " + TRANSFORM( nValue ) + "]"
        RETURN .T.
    ENDPROC
ENDDEFINE
