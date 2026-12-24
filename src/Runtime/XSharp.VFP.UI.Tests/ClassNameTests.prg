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

    CLASS TestButton INHERIT CommandButton
    END CLASS
    CLASS TestButton2 INHERIT TestButton
    END CLASS
    CLASS TestContainer INHERIT Container
    END CLASS

    // The expected values of Class, BaseClass and ParentClass come from VFP 9
    CLASS ClassNameTests

        [Theory, Trait("Category", "ClassNames")];
        [InlineData( TYPEOF( CommandButton ), "Commandbutton", "Commandbutton", "" )];
        [InlineData( TYPEOF( TextBox ), "Textbox", "Textbox", "" )];
        [InlineData( TYPEOF( EditBox ), "Editbox", "Editbox", "" )];
        [InlineData( TYPEOF( XSharp.VFP.UI.Label ), "Label", "Label", "" )];
        [InlineData( TYPEOF( Container ), "Container", "Container", "" )];
        [InlineData( TYPEOF( Header ), "Header", "Header", "" )];
        [InlineData( TYPEOF( XSharp.VFP.UI.Timer ), "Timer", "Timer", "" )];
        [InlineData( TYPEOF( OptionGroup ), "Optiongroup", "Optiongroup", "" )];
        [InlineData( TYPEOF( Relation ), "Relation", "Relation", "" )];
        [InlineData( TYPEOF( TestButton ), "Testbutton", "Commandbutton", "Commandbutton" )];
        [InlineData( TYPEOF( TestButton2 ), "Testbutton2", "Commandbutton", "Testbutton" )];
        [InlineData( TYPEOF( TestContainer ), "Testcontainer", "Container", "Container" )];
        METHOD Names( oType AS Type, cClass AS STRING, cBaseClass AS STRING, cParentClass AS STRING ) AS VOID
            LOCAL oObject := Activator.CreateInstance( oType ) AS OBJECT
            Assert.Equal( cClass, (STRING) IVarGet( oObject, "Class" ) )
            Assert.Equal( cBaseClass, (STRING) IVarGet( oObject, "BaseClass" ) )
            Assert.Equal( cParentClass, (STRING) IVarGet( oObject, "ParentClass" ) )
            // The class library is only filled for a class that is not a base class
            Assert.Equal( cParentClass == "", (STRING) IVarGet( oObject, "ClassLibrary" ) == "" )
        END METHOD
    END CLASS
END NAMESPACE
