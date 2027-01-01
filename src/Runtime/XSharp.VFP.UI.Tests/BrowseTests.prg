//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.IO
USING System.Threading
USING System.Windows.Forms
USING XUnit
USING XSharp.VFP
USING XSharp.VFP.UI

BEGIN NAMESPACE XSharp.VFP.UI.Tests

    // The BROWSE window. Table: ID 10..60, record 2 (20) is deleted. The expected results come from VFP 9.
    CLASS BrowseTests

        [Fact, Trait("Category", "Browse")];
        METHOD AllFieldsFromTheCurrentRecord AS VOID
            RunTest( { =>
                DbGoto( 3 )
                VAR oWindow := Open( BrowseSettings{} )
                Assert.Equal( "BRT", oWindow:Text )
                Assert.Equal( "Id Name Nr", Headers( oWindow ) )
                Assert.Equal( 6, oWindow:Grid:Rows:Count )
                Assert.Equal( 2, oWindow:Grid:CurrentCell:RowIndex )
                Assert.Equal( 3, (INT) RecNo() )
                Assert.True( oWindow:Grid:Columns[2]:ReadOnly )      // AutoIncrement
                Assert.False( oWindow:Grid:Columns[0]:ReadOnly )
                Assert.False( oWindow:IsRowDeleted( 0 ) )
                Assert.True( oWindow:IsRowDeleted( 1 ) )
                Assert.Equal( 3, (INT) RecNo() )
                oWindow:Close()
            } )
        END METHOD

        [Fact, Trait("Category", "Browse")];
        METHOD ThePointerStaysOnTheSelectedRecord AS VOID
            RunTest( { =>
                DbGoto( 2 )
                VAR oWindow := Open( BrowseSettings{} )
                oWindow:Grid:CurrentCell := oWindow:Grid:Rows[4]:Cells[0]
                oWindow:HandleKey( Keys.Escape )
                Assert.True( oWindow:IsDisposed )
                Assert.Equal( 5, (INT) RecNo() )
            } )
        END METHOD

        [Fact, Trait("Category", "Browse")];
        METHOD StartsOnTheRightRowWithAnIndex AS VOID
            RunTest( { =>
                DbCreateIndex( Path.ChangeExtension( DbInfo( DBI_FULLPATH ), ".cdx" ), "-ID", {|| -_FIELD->ID } )
                DbGoto( 5 )
                VAR oWindow := Open( BrowseSettings{} )
                Assert.Equal( 1, oWindow:Grid:CurrentCell:RowIndex )
                Assert.Equal( 5, (INT) RecNo() )
                oWindow:Close()
            } )
        END METHOD

        [Fact, Trait("Category", "Browse")];
        METHOD AtEofTheLastRecordIsSelected AS VOID
            RunTest( { =>
                DbGoBottom()
                DbSkip( 1 )
                VAR oWindow := Open( BrowseSettings{} )
                oWindow:Close()
                Assert.Equal( 6, (INT) RecNo() )
                Assert.False( Eof() )
            } )
        END METHOD

        // FOR selects rows, it is not a filter on the table. The first row is selected
        [Fact, Trait("Category", "Browse")];
        METHOD ForCondition AS VOID
            RunTest( { =>
                DbGoto( 6 )
                VAR oSettings := BrowseSettings{}
                oSettings:ForCondition := {|| _FIELD->ID > 30 }
                VAR oWindow := Open( oSettings )
                Assert.Equal( 3, oWindow:Grid:Rows:Count )
                Assert.Equal( 4, (INT) RecNo() )
                oWindow:Close()
                Assert.Equal( 4, (INT) RecNo() )
                DbGoTop()
                Assert.Equal( 1, (INT) RecNo() )
            } )
        END METHOD

        [Fact, Trait("Category", "Browse")];
        METHOD ForConditionWithoutRecords AS VOID
            RunTest( { =>
                VAR oSettings := BrowseSettings{}
                oSettings:ForCondition := {|| _FIELD->ID > 1000 }
                VAR oWindow := Open( oSettings )
                Assert.Equal( 0, oWindow:Grid:Rows:Count )
                oWindow:Close()
                Assert.True( Eof() )
            } )
        END METHOD

        [Fact, Trait("Category", "Browse")];
        METHOD Fields AS VOID
            RunTest( { =>
                VAR oSettings := BrowseSettings{}
                oSettings:Alias := Alias()
                oSettings:ParseFields( 'name:H="Full name":20, brt.id:R, calc = LEFT(name,1) + "x" + TRANSFORM(id)' )
                VAR oWindow := Open( oSettings )
                VAR oGrid   := oWindow:Grid
                Assert.Equal( "Full name Id Calc", Headers( oWindow ) )
                Assert.Equal( 160, oGrid:Columns[0]:Width )
                Assert.False( oGrid:Columns[0]:ReadOnly )
                Assert.True( oGrid:Columns[1]:ReadOnly )
                Assert.True( oGrid:Columns[2]:ReadOnly )
                Assert.Equal( "40", oGrid:Rows[3]:Cells[1]:FormattedValue:ToString():Trim() )
                Assert.Equal( "Nx40", oGrid:Rows[3]:Cells[2]:FormattedValue:ToString() )
                oWindow:Close()
            } )
        END METHOD

        // The value typed in the cell is written when the window closes, Esc drops it
        [Fact, Trait("Category", "Browse")];
        METHOD EditThenCloseOrEscape AS VOID
            RunTest( { =>
                VAR oWindow := Open( BrowseSettings{} )
                TypeInCell( oWindow:Grid, 2, "77" )
                oWindow:HandleKey( Keys.Control | Keys.W )
                Assert.Equal( 3, (INT) RecNo() )
                Assert.Equal( 77, (INT) FieldGet( 1 ) )
                oWindow := Open( BrowseSettings{} )
                TypeInCell( oWindow:Grid, 3, "88" )
                oWindow:HandleKey( Keys.Escape )
                Assert.Equal( 4, (INT) RecNo() )
                Assert.Equal( 40, (INT) FieldGet( 1 ) )
            } )
        END METHOD

        [Fact, Trait("Category", "Browse")];
        METHOD CtrlYAddsARecord AS VOID
            RunTest( { =>
                VAR oSettings := BrowseSettings{}
                oSettings:NoAppend := TRUE
                VAR oWindow := Open( oSettings )
                oWindow:HandleKey( Keys.Control | Keys.Y )
                oWindow:Close()
                Assert.Equal( 6, (INT) RecCount() )
                oWindow := Open( BrowseSettings{} )
                oWindow:HandleKey( Keys.Control | Keys.Y )
                Assert.Equal( 7, oWindow:Grid:Rows:Count )
                oWindow:Close()
                Assert.Equal( 7, (INT) RecCount() )
                Assert.Equal( 7, (INT) RecNo() )
            } )
        END METHOD

        [Fact, Trait("Category", "Browse")];
        METHOD CtrlTDeletesAndRecalls AS VOID
            RunTest( { =>
                VAR oSettings := BrowseSettings{}
                oSettings:NoDelete := TRUE
                VAR oWindow := Open( oSettings )
                oWindow:HandleKey( Keys.Control | Keys.T )
                Assert.False( oWindow:IsRowDeleted( 0 ) )
                oWindow:Close()
                oWindow := Open( BrowseSettings{} )
                oWindow:HandleKey( Keys.Control | Keys.T )
                Assert.True( oWindow:IsRowDeleted( 0 ) )
                oWindow:HandleKey( Keys.Control | Keys.T )
                Assert.False( oWindow:IsRowDeleted( 0 ) )
                oWindow:Close()
                Assert.Equal( 1, (INT) RecNo() )
            } )
        END METHOD

        [Fact, Trait("Category", "Browse")];
        METHOD NoEdit AS VOID
            RunTest( { =>
                VAR oSettings := BrowseSettings{}
                oSettings:NoEdit := TRUE
                VAR oWindow := Open( oSettings )
                Assert.True( oWindow:Grid:ReadOnly )
                oWindow:Close()
            } )
        END METHOD

        // Without NOWAIT the command waits until the window closes; TIMEOUT closes it
        [Fact, Trait("Category", "Browse")];
        METHOD ModalWithTimeout AS VOID
            RunTest( { =>
                DbGoto( 3 )
                VAR oSettings := BrowseSettings{}
                oSettings:Alias   := Alias()
                oSettings:Title   := "Modal"
                oSettings:Timeout := 0.3
                VAR oWatch := System.Diagnostics.Stopwatch.StartNew()
                Assert.Null( VfpUIProvider{}:Browse( oSettings ) )
                Assert.True( oWatch:ElapsedMilliseconds >= 250 )
                Assert.Equal( 3, (INT) RecNo() )
            } )
        END METHOD

        [Fact, Trait("Category", "Browse")];
        METHOD NoWaitReturnsTheGrid AS VOID
            RunTest( { =>
                VAR oSettings := BrowseSettings{}
                oSettings:Alias  := Alias()
                oSettings:NoWait := TRUE
                DbGoto( 4 )
                VAR oGrid := VfpUIProvider{}:Browse( oSettings ) ASTYPE Grid
                Assert.NotNull( oGrid )
                Assert.Equal( 4, (INT) RecNo() )
                Assert.Equal( 6, oGrid:Rows:Count )
                oGrid:FindForm():Close()
            } )
        END METHOD

        PRIVATE STATIC METHOD TypeInCell( oGrid AS Grid, nRow AS INT, cText AS STRING ) AS VOID
            oGrid:CurrentCell := oGrid:Rows[nRow]:Cells[0]
            Assert.True( oGrid:BeginEdit( TRUE ) )
            oGrid:EditingControl:Text := cText

        PRIVATE STATIC METHOD Headers( oWindow AS BrowseWindow ) AS STRING
            VAR aNames := System.Collections.Generic.List<STRING>{}
            FOREACH oCol AS DataGridViewColumn IN oWindow:Grid:Columns
                aNames:Add( oCol:HeaderText )
            NEXT
            RETURN String.Join( " ", aNames )

        PRIVATE STATIC METHOD Open( oSettings AS BrowseSettings ) AS BrowseWindow
            oSettings:Alias := Alias()
            IF oSettings:Title == NULL
                oSettings:Title := oSettings:Alias
            ENDIF
            VAR oWindow := BrowseWindow{ oSettings }
            oWindow:StartPosition := FormStartPosition.Manual
            oWindow:Location := System.Drawing.Point{ -3000, -3000 }
            oWindow:Show()
            System.Windows.Forms.Application.DoEvents()
            RETURN oWindow

        PRIVATE STATIC METHOD RunTest( test AS Action ) AS VOID
            LOCAL error := NULL AS Exception
            VAR cFolder := Path.Combine( Path.GetTempPath(), "xsbrowse" + Guid.NewGuid():ToString( "N" ) )
            System.IO.Directory.CreateDirectory( cFolder )
            VAR oThread := Thread{ { =>
                TRY
                    XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
                    XSharp.RuntimeState.Deleted := FALSE
                    VAR cTable := Path.Combine( cFolder, "brt.dbf" )
                    DbCreate( cTable, { {"ID","N",4,0}, {"NAME","C",10,0}, {"NR","I:+",4,0} }, "DBFVFP" )
                    Assert.True( DbUseArea( TRUE, "DBFVFP", cTable, "BRT", FALSE, FALSE ) )
                    FOR VAR i := 1 TO 6
                        DbAppend()
                        FieldPut( 1, 10 * i )
                        FieldPut( 2, "N" + i:ToString() )
                    NEXT
                    DbGoto( 2 )
                    DbDelete()
                    DbGoTop()
                    test()
                CATCH e AS Exception
                    error := e
                FINALLY
                    DbCloseAll()
                END TRY
            } }
            oThread:SetApartmentState( ApartmentState.STA )
            oThread:Start()
            oThread:Join()
            GC.Collect()
            GC.WaitForPendingFinalizers()
            TRY
                System.IO.Directory.Delete( cFolder, TRUE )
            CATCH
                NOP
            END TRY
            IF error != NULL
                System.Runtime.ExceptionServices.ExceptionDispatchInfo.Capture( error ):Throw()
            ENDIF

    END CLASS
END NAMESPACE
