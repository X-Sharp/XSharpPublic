//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.IO
USING XUnit
USING XSharp.VFP
USING XSharp.VFP.UI

BEGIN NAMESPACE XSharp.VFP.UI.Tests

    // Names and captions of the columns that the grid creates. The expected values come from VFP 9
    CLASS GridColumnTests

        [Fact, Trait("Category", "Grid")];
        METHOD NamesAndCaptions() AS VOID
            VAR oGrid := NewGrid( 2 )
            Assert.Equal( "Column1 Column2", Names( oGrid ) )
            Assert.Equal( "Header1 Header1", Captions( oGrid ) )
            Assert.Equal( "Header1", oGrid:Column( 1 ):Header:Name )
            oGrid:ColumnCount := 3
            Assert.Equal( "Column1 Column2 Column3", Names( oGrid ) )
            oGrid:ColumnCount := 1
            oGrid:ColumnCount := 3
            Assert.Equal( "Column1 Column2 Column3", Names( oGrid ) )
        END METHOD

        // A new column gets the first name that is free
        [Fact, Trait("Category", "Grid")];
        METHOD FirstFreeName() AS VOID
            VAR oGrid := NewGrid( 3 )
            oGrid:Column( 1 ):Name := "Column4"
            oGrid:ColumnCount := 4
            Assert.Equal( "Column4 Column2 Column3 Column1", Names( oGrid ) )
        END METHOD

        // oGrid.Column2.Header1.Caption, with a type that is only known at run time
        [Fact, Trait("Category", "Grid")];
        METHOD AccessByName() AS VOID
            LOCAL uGrid := NewGrid( 2 ) AS USUAL
            Assert.Equal( "Column2", (STRING) uGrid.Column2.Name )
            Assert.Equal( "Header1", (STRING) uGrid.Column2.Header1.Caption )
            uGrid.Column2.Header1.Caption := "Changed"
            uGrid.COLUMN2.Width := 123
            Assert.Equal( "Header1 Changed", Captions( (Grid) (OBJECT) uGrid ) )
            Assert.Equal( 123, ( (Grid) (OBJECT) uGrid ):Column( 2 ):Width )
            uGrid.Column2.Name := "colName"
            Assert.Equal( "Changed", (STRING) uGrid.colName.Header1.Caption )
            Assert.ThrowsAny<Exception>( { => uGrid.Column2.Name } )
            Assert.ThrowsAny<Exception>( { => uGrid.colName.Header2.Caption } )
        END METHOD

        // Columns that are made with ColumnCount keep the caption Header1. Only the automatic layout uses the name of the field
        [Fact, Trait("Category", "Grid")];
        METHOD CaptionsOfNewColumns() AS VOID
            RunWithTable( { =>
                VAR oGrid := NewGrid( 2 )
                oGrid:Column( 1 ):ControlSource := "GRIDCOL.NVAL"
                Assert.Equal( "Header1 Header1", Captions( oGrid ) )
                oGrid:RecordSource := "GRIDCOL"
                Assert.Equal( "Header1 Header1", Captions( oGrid ) )
                Assert.Equal( "NVAL", oGrid:Column( 2 ):ControlSource:ToUpper() )
                Assert.Equal( "Column1 Column2", Names( oGrid ) )
                // ControlSource does not change the caption
                oGrid:Column( 2 ):ControlSource := "GRIDCOL.DDAY"
                Assert.Equal( "Header1 Header1", Captions( oGrid ) )
            } )
        END METHOD

        [Theory, Trait("Category", "Grid")];
        [InlineData( "Mine", "Mine Header1" )];
        [InlineData( "Header1", "Header1 Header1" )];
        [InlineData( "", " Header1" )];
        METHOD OwnCaption( cCaption AS STRING, cExpected AS STRING ) AS VOID
            RunWithTable( { =>
                VAR oGrid := NewGrid( 2 )
                oGrid:Column( 1 ):Header:Caption := cCaption
                oGrid:RecordSource := "GRIDCOL"
                Assert.Equal( cExpected, Captions( oGrid ) )
            } )
        END METHOD

        // ColumnCount = -1: a column for every field
        [Fact, Trait("Category", "Grid")];
        METHOD ColumnForEveryField() AS VOID
            RunWithTable( { =>
                VAR oGrid := NewGrid( -1 )
                oGrid:RecordSource := "GRIDCOL"
                Assert.Equal( "Column1 Column2 Column3", Names( oGrid ) )
                Assert.Equal( "Cname Nval Dday", Captions( oGrid ) )
            } )
        END METHOD

        // More columns than fields
        [Fact, Trait("Category", "Grid")];
        METHOD MoreColumnsThanFields() AS VOID
            RunWithTable( { =>
                VAR oGrid := NewGrid( 4 )
                oGrid:RecordSource := "GRIDCOL"
                Assert.Equal( "Header1 Header1 Header1 Header1", Captions( oGrid ) )
            } )
        END METHOD

        // ColumnCount can be changed when the grid is bound: the new columns have no field
        [Fact, Trait("Category", "Grid")];
        METHOD CountAfterBinding() AS VOID
            RunWithTable( { =>
                VAR oGrid := NewGrid( 2 )
                oGrid:RecordSource := "GRIDCOL"
                oGrid:ColumnCount := 4
                Assert.Equal( 4, oGrid:ColumnCount )
                Assert.Equal( "Column1 Column2 Column3 Column4", Names( oGrid ) )
                Assert.Equal( "Header1 Header1 Header1 Header1", Captions( oGrid ) )
                Assert.Equal( "", oGrid:Column( 3 ):ControlSource )
                oGrid:Column( 3 ):ControlSource := "GRIDCOL.DDAY"
                Assert.Equal( "Header1 Header1 Header1 Header1", Captions( oGrid ) )
                oGrid:ColumnCount := 1
                Assert.Equal( "Column1", Names( oGrid ) )
                oGrid:ColumnCount := 0
                Assert.Equal( 0, oGrid:ColumnCount )
            } )
        END METHOD

        // After the automatic layout ColumnCount is the number of columns, and it can be changed
        [Fact, Trait("Category", "Grid")];
        METHOD CountOfAutomaticLayout() AS VOID
            RunWithTable( { =>
                VAR oGrid := NewGrid( -1 )
                Assert.Equal( -1, oGrid:ColumnCount )
                oGrid:RecordSource := "GRIDCOL"
                Assert.Equal( 3, oGrid:ColumnCount )
                oGrid:ColumnCount := 2
                Assert.Equal( "Cname Nval", Captions( oGrid ) )
                oGrid:ColumnCount := -1
                Assert.Equal( -1, oGrid:ColumnCount )
                Assert.Equal( "", Names( oGrid ) )
            } )
        END METHOD

        [Fact, Trait("Category", "Grid")];
        METHOD AutomaticAfterFixedCount() AS VOID
            RunWithTable( { =>
                VAR oGrid := NewGrid( 2 )
                oGrid:ColumnCount := -1
                oGrid:RecordSource := "GRIDCOL"
                Assert.Equal( "Cname Nval Dday", Captions( oGrid ) )
            } )
            Assert.ThrowsAny<Exception>( { => NewGrid( -2 ) } )
        END METHOD

        PRIVATE STATIC METHOD NewGrid( nColumns AS INT ) AS Grid
            VAR oGrid := Grid{}
            oGrid:ColumnCount := nColumns
            RETURN oGrid

        PRIVATE STATIC METHOD Names( oGrid AS Grid ) AS STRING
            VAR aNames := System.Collections.Generic.List<STRING>{}
            FOREACH oCol AS Column IN oGrid:Columns
                aNames:Add( oCol:Name )
            NEXT
            RETURN String.Join( " ", aNames )

        PRIVATE STATIC METHOD Captions( oGrid AS Grid ) AS STRING
            VAR aNames := System.Collections.Generic.List<STRING>{}
            FOREACH oCol AS Column IN oGrid:Columns
                aNames:Add( oCol:Header:Caption )
            NEXT
            RETURN String.Join( " ", aNames )

        PRIVATE STATIC METHOD RunWithTable( test AS Action ) AS VOID
            VAR cFolder := Path.Combine( Path.GetTempPath(), Path.GetRandomFileName() )
            System.IO.Directory.CreateDirectory( cFolder )
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            TRY
                VAR cTable := Path.Combine( cFolder, "gridcol.dbf" )
                DbCreate( cTable, { {"CNAME","C",10,0}, {"NVAL","N",5,0}, {"DDAY","D",8,0} }, "DBFVFP" )
                Assert.True( DbUseArea( TRUE, "DBFVFP", cTable, "GRIDCOL", FALSE, FALSE ) )
                DbAppend()
                test()
            FINALLY
                DbCloseAll()
                System.IO.Directory.Delete( cFolder, TRUE )
            END TRY
    END CLASS
END NAMESPACE
