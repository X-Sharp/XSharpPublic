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

    CLASS TestCursor INHERIT DbCursor
    END CLASS
    CLASS TestFoxControl INHERIT FoxControl
    END CLASS
    CLASS TestAdapter INHERIT XSharp.VFP.CursorAdapter
    END CLASS
    CLASS TestNamed INHERIT CommandButton
        CONSTRUCTOR()
            SUPER()
            SELF:Name := "myOwn"
            RETURN
    END CLASS
    // Not a VFP class: CREATEOBJECT() must not change the name
    CLASS TestNotVfp
        PROPERTY Name AS STRING AUTO := ""
    END CLASS
    CLASS TestSpinner INHERIT XSharp.VFP.UI.Spinner
        PUBLIC cEvents := "" AS STRING
        CONSTRUCTOR()
            SUPER()
            SELF:vfpUpClick := "MyUp"
            SELF:vfpDownClick := "MyDown"
            SELF:vfpInteractiveChange := "MyChange"
            SELF:vfpProgrammaticChange := "MyProgrammatic"
            RETURN
        METHOD MyUp() AS VOID STRICT
            SELF:cEvents += "Up "
        METHOD MyDown() AS VOID STRICT
            SELF:cEvents += "Down "
        METHOD MyChange() AS VOID STRICT
            SELF:cEvents += "Change "
        METHOD MyProgrammatic() AS VOID STRICT
            SELF:cEvents += "Programmatic "
    END CLASS

    // The expected values come from VFP 9
    CLASS CreateObjectTests

        [Theory, Trait("Category", "CreateObject")];
        [InlineData( "Spinner", "Spinner", "Spinner", "" )];
        [InlineData( "Cursor", "Cursor", "Cursor", "" )];
        [InlineData( "cuRSor", "Cursor", "Cursor", "" )];
        [InlineData( "Control", "Control", "Control", "" )];
        [InlineData( "CursorAdapter", "Cursoradapter", "Cursoradapter", "" )];
        [InlineData( "TestCursor", "Testcursor", "Cursor", "Cursor" )];
        [InlineData( "TestFoxControl", "Testfoxcontrol", "Control", "Control" )];
        [InlineData( "TestAdapter", "Testadapter", "Cursoradapter", "Cursoradapter" )];
        METHOD BaseClasses( cName AS STRING, cClass AS STRING, cBaseClass AS STRING, cParentClass AS STRING ) AS VOID
            FOREACH VAR oObject IN <OBJECT>{ CreateObject( cName ), NewObject( cName ), NewObject( cName, "library.vcx" ) }
                Assert.Equal( cClass, (STRING) IVarGet( oObject, "Class" ) )
                Assert.Equal( cBaseClass, (STRING) IVarGet( oObject, "BaseClass" ) )
                Assert.Equal( cParentClass, (STRING) IVarGet( oObject, "ParentClass" ) )
            NEXT
        END METHOD

        [Theory, Trait("Category", "CreateObject")];
        [InlineData( "CommandButton", "Command" )];
        [InlineData( "TextBox", "Text" )];
        [InlineData( "EditBox", "Edit" )];
        [InlineData( "Label", "Label" )];
        [InlineData( "CheckBox", "Check" )];
        [InlineData( "ComboBox", "Combo" )];
        [InlineData( "ListBox", "List" )];
        [InlineData( "OptionButton", "Option" )];
        [InlineData( "Spinner", "Spinner" )];
        [InlineData( "Grid", "Grid" )];
        [InlineData( "Timer", "Timer" )];
        [InlineData( "Container", "Container" )];
        [InlineData( "Control", "Control" )];
        [InlineData( "CommandGroup", "Commandgroup" )];
        [InlineData( "OptionGroup", "Optiongroup" )];
        [InlineData( "PageFrame", "Pageframe" )];
        [InlineData( "Column", "Column" )];
        [InlineData( "Header", "Header" )];
        [InlineData( "Form", "Form" )];
        [InlineData( "FormSet", "Formset" )];
        [InlineData( "Session", "Session" )];
        [InlineData( "Cursor", "Cursor" )];
        [InlineData( "Relation", "Relation" )];
        [InlineData( "CursorAdapter", "Cursoradapter" )];
        [InlineData( "XMLAdapter", "Xmladapter" )];
        [InlineData( "XMLField", "Xmlfield" )];
        [InlineData( "XMLTable", "Xmltable" )];
        [InlineData( "ProjectHook", "Projecthook" )];
        [InlineData( "TestButton", "Testbutton" )];
        [InlineData( "TestCursor", "Testcursor" )];
        [InlineData( "TestNamed", "myOwn" )];
        [InlineData( "TestNotVfp", "" )];
        METHOD DefaultNames( cClass AS STRING, cName AS STRING ) AS VOID
            Assert.Equal( cName, (STRING) IVarGet( CreateObject( cClass ), "Name" ) )
            Assert.Equal( cName, (STRING) IVarGet( NewObject( cClass ), "Name" ) )
        END METHOD

        [Fact, Trait("Category", "CreateObject")];
        METHOD NoNameWithoutCreateObject() AS VOID
            // The Windows Forms designer depends on this
            Assert.Equal( "", CommandButton{}:Name )
        END METHOD

        [Fact, Trait("Category", "CreateObject")];
        METHOD AddObjectName() AS VOID
            LOCAL oForm := XSharp.VFP.UI.Form{} AS XSharp.VFP.UI.Form
            oForm:AddObject( "txt1", "TextBox" )
            Assert.Equal( 1, oForm:Controls:Count )
            Assert.Equal( "TXT1", oForm:Controls[0]:Name )
        END METHOD

        [Fact, Trait("Category", "CreateObject")];
        METHOD SpinnerLimits() AS VOID
            LOCAL oSpinner := XSharp.VFP.UI.Spinner{} AS XSharp.VFP.UI.Spinner
            Assert.Equal( 0, (INT) oSpinner:Value )
            // The default limits of Windows Forms are 0 and 100
            oSpinner:Value := 5000
            Assert.Equal( 5000, (INT) oSpinner:Value )
            oSpinner:Value := -5000
            Assert.Equal( -5000, (INT) oSpinner:Value )
            oSpinner:SpinnerHighValue := 10
            // Like in VFP this limit is only for the arrows
            oSpinner:Value := 50
            Assert.Equal( 50, (INT) oSpinner:Value )
        END METHOD

        [Fact, Trait("Category", "CreateObject")];
        METHOD SpinnerEvents() AS VOID
            LOCAL oSpinner := TestSpinner{} AS TestSpinner
            Assert.Equal( "", oSpinner:cEvents )
            oSpinner:UpButton()
            Assert.Equal( "Change Up ", oSpinner:cEvents )
            Assert.Equal( 1, (INT) oSpinner:Value )
            oSpinner:cEvents := ""
            oSpinner:DownButton()
            Assert.Equal( "Change Down ", oSpinner:cEvents )
            Assert.Equal( 0, (INT) oSpinner:Value )
            oSpinner:cEvents := ""
            oSpinner:Value := 5
            Assert.Equal( "Programmatic ", oSpinner:cEvents )
        END METHOD

        [Fact, Trait("Category", "CreateObject")];
        METHOD CursorAdapterType() AS VOID
            // The class is in XSharp.Data. Older versions of XSharp.VFP.UI had an empty class with the same name
            Assert.Equal( TYPEOF( XSharp.VFP.CursorAdapter ), CreateObject( "CursorAdapter" ):GetType() )
            Assert.Equal( TYPEOF( XSharp.VFP.CursorAdapter ), NewObject( "cursoradapter" ):GetType() )
        END METHOD

        [Fact, Trait("Category", "CreateObject")];
        METHOD CursorAdapterName() AS VOID
            Assert.Equal( "Cursoradapter", XSharp.VFP.CursorAdapter{}:Name )
            Assert.Equal( "Testadapter", TestAdapter{}:Name )
        END METHOD

        [Fact, Trait("Category", "CreateObject")];
        METHOD UnknownClass() AS VOID
            Assert.ThrowsAny<Exception>( { => CreateObject( "ThisClassDoesNotExist" ) } )
        END METHOD
    END CLASS
END NAMESPACE
