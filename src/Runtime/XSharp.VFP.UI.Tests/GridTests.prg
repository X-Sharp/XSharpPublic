//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.ComponentModel
USING System.IO
USING System.Threading
USING System.Windows.Forms
USING XUnit
USING XSharp.VFP.UI

BEGIN NAMESPACE XSharp.VFP.UI.Tests

    // A Grid bound to a work area shows the visible records only: SET DELETED ON, SET FILTER,
    // an index with a FOR condition. Table: ID 10..60, records 2 (20) and 5 (50) are deleted.
    CLASS GridHiddenRecordsTests

        [Fact, Trait("Category", "Grid")];
        METHOD AllRecords AS VOID
            RunWithGrid( FALSE, { => NoSetup() }, { oGrid =>
                Assert.Equal( "10 20 30 40 50 60", Ids( oGrid ) )
            } )
        END METHOD

        [Fact, Trait("Category", "Grid")];
        METHOD SetDeletedOn AS VOID
            RunWithGrid( TRUE, { => NoSetup() }, { oGrid =>
                Assert.Equal( "10 30 40 60", Ids( oGrid ) )
            } )
        END METHOD

        [Fact, Trait("Category", "Grid")];
        METHOD SetFilter AS VOID
            RunWithGrid( FALSE, { => FilterOver30() }, { oGrid =>
                Assert.Equal( "40 50 60", Ids( oGrid ) )
            } )
        END METHOD

        [Fact, Trait("Category", "Grid")];
        METHOD IndexAndSetDeletedOn AS VOID
            RunWithGrid( TRUE, { => DescendingIndex() }, { oGrid =>
                Assert.Equal( "60 40 30 10", Ids( oGrid ) )
            } )
        END METHOD

        [Fact, Trait("Category", "Grid")];
        METHOD IndexWithCondition AS VOID
            RunWithGrid( FALSE, { => ConditionalIndex() }, { oGrid =>
                Assert.Equal( "40 50 60", Ids( oGrid ) )
            } )
        END METHOD

        [Fact, Trait("Category", "Grid")];
        METHOD NoVisibleRecord AS VOID
            RunWithGrid( FALSE, { => DbSetFilter( {|| _FIELD->ID > 99 }, "ID > 99" ) }, { oGrid =>
                Assert.Equal( 0, oGrid:Rows:Count )
            } )
        END METHOD

        // The position of the work area is not changed by reading the rows
        [Fact, Trait("Category", "Grid")];
        METHOD RefreshReadsTheRowsAgain AS VOID
            RunWithGrid( FALSE, { => NoSetup() }, { oGrid =>
                Assert.Equal( 6, oGrid:Rows:Count )
                FilterOver30()
                DbGoto( 6 )
                oGrid:Refresh()
                Assert.Equal( 6, (INT) RecNo() )
                Assert.Equal( "40 50 60", Ids( oGrid ) )
                // a record deleted by the program
                XSharp.RuntimeState.Deleted := TRUE
                oGrid:Refresh()
                Assert.Equal( "40 60", Ids( oGrid ) )
                // everything visible again
                XSharp.RuntimeState.Deleted := FALSE
                DbClearFilter()
                oGrid:Refresh()
                Assert.Equal( "10 20 30 40 50 60", Ids( oGrid ) )
            } )
        END METHOD

        // Refreshing the form refreshes the rows of its grids, and keeps the position
        [Fact, Trait("Category", "Grid")];
        METHOD FormRefreshReadsTheRowsAgain AS VOID
            RunWithGrid( FALSE, { => NoSetup() }, { oGrid =>
                Assert.Equal( 6, oGrid:Rows:Count )
                XSharp.RuntimeState.Deleted := TRUE
                DbGoto( 6 )
                oGrid:FindForm():Refresh()
                Assert.Equal( 6, (INT) RecNo() )
                Assert.Equal( 3, RecordMarkRow( oGrid ) )       // 4th visible record
                Assert.Equal( "10 30 40 60", Ids( oGrid ) )
            } )
        END METHOD

        // The record mark is on the row of the current record, not on row RecNo() - 1
        [Fact, Trait("Category", "Grid")];
        METHOD RecordMarkFollowsTheVisibleRows AS VOID
            RunWithGrid( TRUE, { => NoSetup() }, { oGrid =>
                DbGoto( 4 )
                oGrid:Refresh()
                Assert.Equal( 2, RecordMarkRow( oGrid ) )
                DbGoBottom()
                DbSkip( 1 )
                oGrid:Refresh()
                Assert.True( Eof() )
                Assert.Equal( 3, RecordMarkRow( oGrid ) )       // EOF: the last row
            } )
        END METHOD

        [Fact, Trait("Category", "Grid")];
        METHOD EditWritesToTheRightRecord AS VOID
            RunWithGrid( TRUE, { => NoSetup() }, { oGrid =>
                oGrid:CurrentCell := oGrid:Rows[2]:Cells[0]      // ID 40, record 4
                oGrid:CurrentCell:Value := 41
                oGrid:EndEdit()
                DbGoto( 4 )
                Assert.Equal( 41, (INT) FieldGet( 1 ) )
                Assert.Equal( "10 30 41 60", Ids( oGrid ) )
            } )
        END METHOD

        // A click on a column header sorts with ApplySort()
        [Fact, Trait("Category", "Grid")];
        METHOD SortWithHiddenRecords AS VOID
            RunWithGrid( TRUE, { => NoSetup() }, { oGrid =>
                Assert.Equal( "10 30 40 60", Ids( oGrid ) )
                oGrid:Sort( oGrid:Columns[0], ListSortDirection.Ascending )
                Assert.Equal( "10 30 40 60", Ids( oGrid ) )
                oGrid:Sort( oGrid:Columns[0], ListSortDirection.Descending )
                Assert.Equal( "60 40 30 10", Ids( oGrid ) )
            } )
        END METHOD

        // The first sort of a column creates the index, the next ones only change its direction
        [Fact, Trait("Category", "Grid")];
        METHOD FirstSortDescending AS VOID
            RunWithGrid( FALSE, { => NoSetup() }, { oGrid =>
                oGrid:Sort( oGrid:Columns[0], ListSortDirection.Descending )
                Assert.Equal( "60 50 40 30 20 10", Ids( oGrid ) )
                oGrid:Sort( oGrid:Columns[0], ListSortDirection.Ascending )
                Assert.Equal( "10 20 30 40 50 60", Ids( oGrid ) )
            } )
        END METHOD

        // Data source: an appended record is shown at the end
        [Fact, Trait("Category", "Grid")];
        METHOD AppendedRecordIsShown AS VOID
            RunWithGrid( TRUE, { => NoSetup() }, { oGrid =>
                VAR oSource := VFPDbDataSource.CreateForCurrentArea()
                Assert.Equal( 4, oSource:Count )
                oSource:AddNew()
                Assert.Equal( 5, oSource:Count )
                Assert.Equal( 7, (INT) ((DbRecord) oSource[4]):RecNo )
                Assert.Equal( 6, (INT) ((DbRecord) oSource[3]):RecNo )
            } )
        END METHOD

        PRIVATE STATIC indexFile AS STRING

        PRIVATE STATIC METHOD NoSetup() AS VOID
            RETURN

        PRIVATE STATIC METHOD FilterOver30() AS VOID
            DbSetFilter( {|| _FIELD->ID > 30 }, "ID > 30" )

        PRIVATE STATIC METHOD DescendingIndex() AS VOID
            DbCreateIndex( indexFile, "-ID", {|| -_FIELD->ID } )

        PRIVATE STATIC METHOD ConditionalIndex() AS VOID
            OrdCondSet( "ID > 30", {|| _FIELD->ID > 30 } )
            OrdCreate( indexFile, "BIGID", "ID", {|| _FIELD->ID } )

        PRIVATE STATIC METHOD RecordMarkRow( oGrid AS Grid ) AS INT
            VAR oField := TypeOf( Grid ):GetField( "_recordMarkRow", System.Reflection.BindingFlags.Instance | System.Reflection.BindingFlags.NonPublic )
            RETURN (INT) oField:GetValue( oGrid )

        PRIVATE STATIC METHOD Ids( oGrid AS Grid ) AS STRING
            VAR ids := List<STRING>{}
            FOREACH oRow AS DataGridViewRow IN oGrid:Rows
                ids:Add( oRow:Cells[0]:Value:ToString():Trim() )
            NEXT
            RETURN String.Join( " ", ids )

        // WinForms needs an STA thread. The work areas and settings belong to that thread.
        PRIVATE STATIC METHOD RunWithGrid( lDeleted AS LOGIC, setup AS Action, test AS Action<Grid> ) AS VOID
            LOCAL error := NULL AS Exception
            VAR cFolder := Path.Combine( Path.GetTempPath(), "xsgrid" + Guid.NewGuid():ToString( "N" ) )
            System.IO.Directory.CreateDirectory( cFolder )
            VAR oThread := Thread{ { =>
                TRY
                    ShowGrid( cFolder, lDeleted, setup, test )
                CATCH e AS Exception
                    error := e
                END TRY
            } }
            oThread:SetApartmentState( ApartmentState.STA )
            oThread:Start()
            oThread:Join()
            // The finalizer of DbDataSource deletes its sort index: let it run before the folder is deleted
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

        PRIVATE STATIC METHOD ShowGrid( cFolder AS STRING, lDeleted AS LOGIC, setup AS Action, test AS Action<Grid> ) AS VOID
            VAR cTable := Path.Combine( cFolder, "gridtest.dbf" )
            XSharp.RuntimeState.Dialect := XSharpDialect.FoxPro
            XSharp.RuntimeState.Deleted := FALSE
            VAR oForm := XSharp.VFP.UI.Form{}
            TRY
                DbCreate( cTable, { {"ID","N",4,0}, {"NAME","C",10,0} }, "DBFVFP" )
                Assert.True( DbUseArea( TRUE, "DBFVFP", cTable, "GRIDTEST", FALSE, FALSE ) )
                FOR VAR i := 1 TO 6
                    DbAppend()
                    FieldPut( 1, 10 * i )
                NEXT
                DbGoto( 2 )
                DbDelete()
                DbGoto( 5 )
                DbDelete()
                DbCommit()
                indexFile := Path.Combine( cFolder, "gridtest.cdx" )
                setup()
                XSharp.RuntimeState.Deleted := lDeleted
                DbGoTop()
                VAR oGrid := Grid{}
                oGrid:ColumnCount := -1
                oForm:Controls:Add( oGrid )
                oForm:ShowInTaskbar := FALSE
                oForm:StartPosition := FormStartPosition.Manual
                oForm:Location := System.Drawing.Point{ -3000, -3000 }
                oGrid:RecordSource := "GRIDTEST"
                oForm:Show()
                System.Windows.Forms.Application.DoEvents()
                test( oGrid )
            FINALLY
                oForm:Dispose()
                DbCloseAll()
            END TRY

    END CLASS
END NAMESPACE
