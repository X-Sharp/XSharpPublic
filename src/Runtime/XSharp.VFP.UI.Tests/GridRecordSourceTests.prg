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

    // RecordSource of a grid: all the expected values were recorded in VFP 9
    CLASS GridRecordSourceTests

        // Another record source: the columns stay, and column n shows field n
        [Fact, Trait("Category", "Grid")];
        METHOD OtherSource() AS VOID
            RunWithTables( { =>
                VAR oGrid := NewGrid( -1, "GRIDA" )
                Assert.Equal( "Column1/AA/Aa Column2/BB/Bb", State( oGrid ) )
                oGrid:RecordSource := "GRIDB"
                Assert.Equal( "GRIDB", oGrid:RecordSource )
                Assert.Equal( "Column1/XX/Xx Column2/YY/Yy", State( oGrid ) )
                oGrid:RecordSource := "GRIDA"
                Assert.Equal( "Column1/AA/Aa Column2/BB/Bb", State( oGrid ) )
            } )
        END METHOD

        // Fewer fields than columns
        [Fact, Trait("Category", "Grid")];
        METHOD FewerFields() AS VOID
            RunWithTables( { =>
                VAR oGrid := NewGrid( -1, "GRIDB" )
                oGrid:RecordSource := "GRIDA"
                Assert.Equal( "Column1/AA/Aa Column2/BB/Bb Column3//", State( oGrid ) )
            } )
        END METHOD

        // The name, width and caption that were set by the program stay, the ControlSource does not
        [Fact, Trait("Category", "Grid")];
        METHOD OwnProperties() AS VOID
            RunWithTables( { =>
                VAR oGrid := NewGrid( -1, "GRIDA" )
                VAR oCol := oGrid:Column( 1 )
                oCol:Name := "colX"
                oCol:Width := 33
                oCol:Header:Caption := "Mine"
                oGrid:Column( 2 ):ControlSource := "GRIDA.AA"
                Assert.Equal( "colX/AA/Mine Column2/AA/Bb", State( oGrid ) )
                oGrid:RecordSource := "GRIDB"
                Assert.Equal( "colX/XX/Mine Column2/YY/Yy", State( oGrid ) )
                Assert.Equal( 33, oGrid:Column( 1 ):Width )
            } )
        END METHOD

        // The same record source again also resets the ControlSource of the columns
        [Fact, Trait("Category", "Grid")];
        METHOD SameSource() AS VOID
            RunWithTables( { =>
                VAR oGrid := NewGrid( 2, "GRIDA" )
                oGrid:Column( 1 ):ControlSource := "BB"
                oGrid:RecordSource := "grida"
                Assert.Equal( "Column1/AA/Header1 Column2/BB/Header1", State( oGrid ) )
            } )
        END METHOD

        // ControlSource before the first RecordSource: a form that was made in the designer
        [Fact, Trait("Category", "Grid")];
        METHOD ControlSourceBeforeFirstSource() AS VOID
            RunWithTables( { =>
                VAR oGrid := Grid{}
                oGrid:ColumnCount := 2
                oGrid:Column( 1 ):ControlSource := "GRIDA.BB"
                oGrid:Column( 2 ):ControlSource := "GRIDA.AA"
                oGrid:RecordSource := "GRIDA"
                Assert.Equal( "Column1/BB/Header1 Column2/AA/Header1", State( oGrid ) )
            } )
        END METHOD

        // No record source, or a table that is not open: columns without a field
        [Theory, Trait("Category", "Grid")];
        [InlineData( "" )];
        [InlineData( "NOSUCH" )];
        METHOD NoTable( cSource AS STRING ) AS VOID
            RunWithTables( { =>
                VAR oGrid := NewGrid( -1, "GRIDA" )
                oGrid:RecordSource := cSource
                Assert.Equal( cSource, oGrid:RecordSource )
                Assert.Equal( "Column1//Aa Column2//Bb", State( oGrid ) )
                Assert.Null( oGrid:DataSource )
                oGrid:RecordSource := "GRIDB"
                Assert.Equal( "Column1/XX/Xx Column2/YY/Yy", State( oGrid ) )
            } )
        END METHOD

        // The table is closed: the columns are removed, without an error dialog
        [Fact, Trait("Category", "Grid")];
        METHOD TableClosed() AS VOID
            RunWithTables( { =>
                BEGIN USING VAR oForm := Form{}
                    VAR oGrid := NewGrid( 2, "GRIDA" )
                    oForm:Controls:Add( oGrid )
                    oForm:Show()
                    GRIDA->( DbCloseArea() )
                    oGrid:Refresh()
                    oForm:Refresh()
                    Assert.Equal( 0, oGrid:ColumnCount )
                    Assert.Equal( "GRIDA", oGrid:RecordSource )
                    oGrid:RecordSource := "GRIDB"
                    Assert.Equal( "Column1/XX/Xx Column2/YY/Yy Column3/ZZ/Zz", State( oGrid ) )
                END USING
            } )
        END METHOD

        // The current work area and the record pointers do not change
        [Fact, Trait("Category", "Grid")];
        METHOD RecordPointer() AS VOID
            RunWithTables( { =>
                GRIDA->( DbGoto( 2 ) )
                GRIDB->( DbGoto( 3 ) )
                DbSelectArea( "GRIDB" )
                VAR oGrid := NewGrid( -1, "GRIDA" )
                Assert.Equal( 2, (INT) GRIDA->( RecNo() ) )
                oGrid:RecordSource := "GRIDB"
                Assert.Equal( 2, (INT) GRIDA->( RecNo() ) )
                Assert.Equal( 3, (INT) GRIDB->( RecNo() ) )
                Assert.Equal( "GRIDB", Alias() )
                GRIDA->( DbGoBottom(), DbSkip( 1 ) )
                oGrid:RecordSource := "GRIDA"
                Assert.True( GRIDA->( Eof() ) )
            } )
        END METHOD

        // A grid without a record source shows the work area that was selected when it was created
        [Fact, Trait("Category", "Grid")];
        METHOD CurrentWorkArea() AS VOID
            RunWithTables( { =>
                BEGIN USING VAR oForm := Form{}
                    DbSelectArea( "GRIDA" )
                    oForm:AddObject( "g1", "Grid" )
                    VAR oGrid := (Grid) oForm:Controls[ 0 ]
                    DbSelectArea( "GRIDB" )
                    Assert.Equal( "GRIDA", oGrid:RecordSource )
                    Assert.Equal( "Column1/AA/Aa Column2/BB/Bb", State( oGrid ) )
                    oForm:Show()
                    Assert.Equal( "GRIDA", oGrid:RecordSource )
                END USING
            } )
        END METHOD

        // The same for a grid that is not made with AddObject(), when the form is shown
        [Theory, Trait("Category", "Grid")];
        [InlineData( TRUE, "GRIDA" )];
        [InlineData( FALSE, "" )];
        METHOD CurrentWorkAreaWhenShown( lOpen AS LOGIC, cExpected AS STRING ) AS VOID
            RunWithTables( { =>
                IF lOpen
                    DbSelectArea( "GRIDA" )
                ELSE
                    DbSelectArea( 0 )
                ENDIF
                BEGIN USING VAR oForm := Form{}
                    VAR oGrid := Grid{}
                    DbSelectArea( "GRIDB" )
                    oForm:Controls:Add( oGrid )
                    oForm:Show()
                    Assert.Equal( cExpected, oGrid:RecordSource )
                    Assert.Equal( IIF( lOpen, 2, -1 ), oGrid:ColumnCount )
                END USING
            } )
        END METHOD

        PRIVATE STATIC METHOD NewGrid( nColumns AS INT, cSource AS STRING ) AS Grid
            VAR oGrid := Grid{}
            oGrid:ColumnCount := nColumns
            oGrid:RecordSource := cSource
            RETURN oGrid

        // Name/ControlSource/Caption of every column
        PRIVATE STATIC METHOD State( oGrid AS Grid ) AS STRING
            VAR aNames := System.Collections.Generic.List<STRING>{}
            FOREACH oCol AS Column IN oGrid:Columns
                aNames:Add( oCol:Name + "/" + oCol:ControlSource:ToUpper() + "/" + oCol:Header:Caption )
            NEXT
            RETURN String.Join( " ", aNames )

        PRIVATE STATIC METHOD RunWithTables( test AS Action ) AS VOID
            VAR cFolder := Path.Combine( Path.GetTempPath(), Path.GetRandomFileName() )
            System.IO.Directory.CreateDirectory( cFolder )
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            TRY
                NewTable( cFolder, "GRIDA", { {"AA","C",5,0}, {"BB","C",5,0} } )
                NewTable( cFolder, "GRIDB", { {"XX","C",5,0}, {"YY","N",5,0}, {"ZZ","D",8,0} } )
                test()
            FINALLY
                DbCloseAll()
                System.IO.Directory.Delete( cFolder, TRUE )
            END TRY

        PRIVATE STATIC METHOD NewTable( cFolder AS STRING, cAlias AS STRING, aStruct AS ARRAY ) AS VOID
            VAR cTable := Path.Combine( cFolder, cAlias + ".dbf" )
            DbCreate( cTable, aStruct, "DBFVFP" )
            Assert.True( DbUseArea( TRUE, "DBFVFP", cTable, cAlias, FALSE, FALSE ) )
            FOR VAR i := 1 TO 3
                DbAppend()
            NEXT
    END CLASS
END NAMESPACE
