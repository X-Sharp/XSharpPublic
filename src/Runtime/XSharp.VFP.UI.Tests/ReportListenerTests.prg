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

    CLASS TestReportListener INHERIT ReportListener
    END CLASS

    // The expected values come from VFP 9
    CLASS ReportListenerTests

        [Fact, Trait("Category", "ReportListener")];
        METHOD DefaultValues AS VOID
            VAR oListener := ReportListener{}
            Assert.Equal( "Reportlistener", oListener:Name )
            Assert.Equal( "Reportlistener", oListener:Class )
            Assert.Equal( "Reportlistener", oListener:BaseClass )
            Assert.Equal( "", oListener:ParentClass )
            Assert.Equal( -1, (INT) oListener:LISTENERTYPE )
            Assert.Equal( -1, (INT) oListener:OUTPUTTYPE )
            Assert.Equal( -1, (INT) oListener:FRXDATASESSION )
            Assert.Equal( 1, (INT) oListener:CURRENTDATASESSION )
            Assert.Equal( 0, (INT) oListener:GDIPLUSGRAPHICS )
            Assert.Equal( 0, (INT) oListener:SENDGDIPLUSIMAGE )
            Assert.Equal( "", (STRING) oListener:PRINTJOBNAME )
            Assert.True( (LOGIC) oListener:DYNAMICLINEHEIGHT )
            Assert.Equal( "L", XSharp.VFP.Functions.VarType( oListener:QUIETMODE ) )
            Assert.False( (LOGIC) oListener:QUIETMODE )
            Assert.False( (LOGIC) oListener:TWOPASSPROCESS )
            Assert.False( (LOGIC) oListener:ALLOWMODALMESSAGES )
            Assert.Equal( "X", XSharp.VFP.Functions.VarType( oListener:COMMANDCLAUSES ) )
            Assert.Equal( "X", XSharp.VFP.Functions.VarType( oListener:PREVIEWCONTAINER ) )
        END METHOD

        [Fact, Trait("Category", "ReportListener")];
        METHOD SubClassNames AS VOID
            VAR oListener := TestReportListener{}
            Assert.Equal( "Testreportlistener", oListener:Name )
            Assert.Equal( "Testreportlistener", oListener:Class )
            Assert.Equal( "Reportlistener", oListener:BaseClass )
            Assert.Equal( "Reportlistener", oListener:ParentClass )
        END METHOD

        [Theory, Trait("Category", "ReportListener")];
        [InlineData( -1, TRUE )];
        [InlineData( 0, TRUE )];
        [InlineData( 3, TRUE )];
        [InlineData( 4, FALSE )];
        [InlineData( 5, FALSE )];
        METHOD SupportsListenerType( nType AS INT, lExpected AS LOGIC ) AS VOID
            Assert.Equal( lExpected, (LOGIC) ReportListener{}:SUPPORTSLISTENERTYPE( nType ) )
        END METHOD

        [Fact, Trait("Category", "ReportListener")];
        METHOD MethodResults AS VOID
            VAR oListener := ReportListener{}
            Assert.True( (LOGIC) oListener:CANCELREPORT() )
            Assert.True( (LOGIC) oListener:DOSTATUS( "a" ) )
            Assert.False( (LOGIC) oListener:INCLUDEPAGEINOUTPUT( 1 ) )
            Assert.Equal( 0, (INT) oListener:GETPAGEHEIGHT() )
        END METHOD
    END CLASS
END NAMESPACE
