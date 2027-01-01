USING System
USING System.IO
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests

[Trait("Suite", "EmbeddedSQL")];
CLASS BufferedImportTests

    PRIVATE STATIC METHOD CheckRow(key AS INT, note AS STRING) AS VOID
        Check.Equal(key, (INT)FieldGet(1))
        Check.Equal(note, ((STRING)FieldGet(2)):TrimEnd())

    [Theory, InlineData(3, FALSE), InlineData(3, TRUE), InlineData(5, FALSE), InlineData(5, TRUE)];
    METHOD AppendFromFile(mode AS INT, withMemo AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            IF withMemo
                CREATE TABLE feeder FREE (id I, notes M)
            ELSE
                CREATE TABLE feeder FREE (id I, notes C(8))
            ENDIF
            INSERT INTO feeder VALUES (1, "abc")
            INSERT INTO feeder VALUES (2, "def")
            USE
            IF withMemo
                CREATE TABLE sink FREE (id I, notes M)
            ELSE
                CREATE TABLE sink FREE (id I, notes C(8))
            ENDIF
            INSERT INTO sink VALUES (4, "z")
            Check.True(CursorSetProp("Buffering", mode))
            REPLACE notes WITH "pending"
            APPEND FROM feeder
            Check.Equal(2, (INT)_TALLY)
            Check.Equal("SINK", Alias():ToUpperInvariant())
            Check.Equal(3, (INT)RecCount())
            Check.Equal(IIF(mode >= 4, -2, 3), FoxRecNo())
            Check.Equal(IIF(mode >= 4, "344", "111"), (STRING)GetFldState(-1))
            CheckRow(2, "def")
            // VFP submits the final file row in row mode before returning.
            Check.Equal(IIF(mode >= 4, 3, 0), TableRevert(TRUE))
            IF mode >= 4
                Check.Equal(1, (INT)RecCount())
                GO TOP
                CheckRow(4, "z")
                REPLACE notes WITH "pending"
                APPEND FROM feeder
                Check.True(TableUpdate(1))
            ENDIF
            USE
            USE sink EXCLUSIVE
            Check.Equal(3, (INT)RecCount())
            CheckRow(4, "pending")
            GO 2
            CheckRow(1, "abc")
            GO 3
            CheckRow(2, "def")
        }, FALSE)

    PRIVATE STATIC METHOD ReopenSink(mode AS INT) AS VOID
        IF mode > 1
            Check.True(TableUpdate(1))
        ENDIF
        USE
        USE sink EXCLUSIVE

    [Theory, InlineData(1, FALSE), InlineData(1, TRUE), InlineData(3, FALSE), ;
        InlineData(3, TRUE), InlineData(5, FALSE), InlineData(5, TRUE)];
    METHOD AppendFromDbfAutoIncrement(mode AS INT, generated AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            IF generated
                CREATE TABLE feeder FREE (id I AUTOINC NEXTVALUE 87, qty I)
                INSERT INTO feeder (qty) VALUES (111)
            ELSE
                CREATE TABLE feeder FREE (id I, qty I)
                INSERT INTO feeder VALUES (87, 111)
            ENDIF
            USE
            CREATE TABLE sink FREE (id I AUTOINC NEXTVALUE 40 STEP 2, qty I)
            Check.True(CursorSetProp("Buffering", mode))
            Check.True(CursorSetProp("AutoIncError", TRUE))
            _TALLY := 8
            Check.Equal(2088u, Check.ThrowsAny<Error>((Action){ =>
                APPEND FROM feeder FOR .F.
            }):SubCode)
            Check.Equal(2088u, Check.ThrowsAny<Error>((Action){ =>
                APPEND FROM feeder
            }):SubCode)
            Check.Equal(8, (INT)_TALLY)
            Check.Equal(0, (INT)RecCount())
            APPEND FROM feeder FIELDS qty
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(40, (INT)FieldGet(1))
            Check.Equal(111, (INT)FieldGet(2))
            Check.True(CursorSetProp("AutoIncError", FALSE))
            APPEND FROM feeder
            Check.Equal(1, (INT)_TALLY)
            ReopenSink(mode)
            Check.Equal(2, (INT)RecCount())
            GO 2
            Check.Equal(42, (INT)FieldGet(1))
            Check.Equal(111, (INT)FieldGet(2))
        }, FALSE)

    [Theory, InlineData(1), InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD SelfImportStopsAtInitialRecordCount(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE sink FREE (id I, notes M)
            INSERT INTO sink VALUES (1, "alpha")
            INSERT INTO sink VALUES (2, "hidden")
            DELETE
            INSERT INTO sink VALUES (3, "gamma")
            USE
            USE sink SHARED ALIAS edits
            SET DELETED ON
            Check.True(CursorSetProp("Buffering", mode))
            // The guard bounds the test even if the source starts reading its own appends.
            APPEND FROM sink FOR RecNo() <= 7
            Check.Equal(2, (INT)_TALLY)
            Check.Equal(IIF(mode >= 4, -2, 5), FoxRecNo())
            CheckRow(3, "gamma")
            ReopenSink(mode)
            Check.Equal(5, (INT)RecCount())
            GO 4
            CheckRow(1, "alpha")
            GO 5
            CheckRow(3, "gamma")
        }, FALSE)

    [Fact];
    METHOD SelfImportReservesOnlySourceKeys() AS VOID
        FIELD qty
        RunInEmbeddedSqlScope({ =>
            CREATE TABLE sink FREE (id I AUTOINC NEXTVALUE 40 STEP 2, qty I)
            USE
            USE sink SHARED ALIAS edits
            APPEND FROM sink FIELDS qty
            Check.Equal(0, (INT)_TALLY)
            INSERT INTO edits (qty) VALUES (10)
            INSERT INTO edits (qty) VALUES (20)
            APPEND FROM sink FIELDS qty FOR RecNo() <= 3 .AND. qty == 10
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(44, (INT)FieldGet(1))
            Check.Equal(10, (INT)FieldGet(2))
            APPEND BLANK
            // The rejected original row consumes 46. The copy is never scanned.
            Check.Equal(48, (INT)FieldGet(1))
        }, FALSE)

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD DbfNumericText(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE feeder FREE (qty C(16), amount V(16), cost C(16), weight V(16), price C(16))
            INSERT INTO feeder VALUES ("1e2", "12.34 EUR", "1,234.50", "2E-1", "1.25e+2")
            INSERT INTO feeder VALUES ("-2.99kg", "n/a", ".25kg", "+12x", "$12.50")
            USE
            CREATE TABLE sink FREE (qty I, amount N(10,3), cost B, weight F(10,3), price Y)
            Check.True(CursorSetProp("Buffering", mode))
            APPEND FROM feeder
            Check.Equal(2, (INT)_TALLY)
            ReopenSink(mode)
            Check.Equal(100, (INT)FieldGet(1))
            Check.Equal((REAL8)12.34, (REAL8)FieldGet(2))
            Check.Equal((REAL8)1, (REAL8)FieldGet(3))
            Check.Equal((REAL8)0.2, (REAL8)FieldGet(4))
            Check.Equal((REAL8)125, (REAL8)FieldGet(5))
            GO 2
            Check.Equal(-2, (INT)FieldGet(1))
            Check.Equal((REAL8)0, (REAL8)FieldGet(2))
            Check.Equal((REAL8)0.25, (REAL8)FieldGet(3))
            Check.Equal((REAL8)12, (REAL8)FieldGet(4))
            Check.Equal((REAL8)0, (REAL8)FieldGet(5))
        }, FALSE)

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD DbfMemoToNumeric(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE feeder FREE (qty M, notes M, amount M, cost M, weight M, price M, details M)
            INSERT INTO feeder VALUES ("123", "alpha", "1.25", "2.5", "3", "4", "copied")
            USE
            CREATE DATABASE importdata
            CREATE TABLE sink (qty I DEFAULT 98, notes M, amount N(10,3), cost B, weight F(10,3), price Y, details C(8))
            Check.True(CursorSetProp("Buffering", mode))
            APPEND FROM feeder
            Check.Equal(1, (INT)_TALLY)
            IF mode == 5
                Check.Equal("34444444", (STRING)GetFldState(-1))
            ENDIF
            ReopenSink(mode)
            CheckRow(0, "alpha")
            FOR VAR pos := 3 TO 6
                Check.Equal((REAL8)0, (REAL8)FieldGet(pos))
            NEXT
            Check.Equal("copied", ((STRING)FieldGet(7)):TrimEnd())
        }, FALSE)

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD AppendFromDbfConversions(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE feeder FREE (id I NOT NULL, qty N(8,2))
            INSERT INTO feeder VALUES (111, 12.99)
            INSERT INTO feeder VALUES (222, -14.75)
            USE
            CREATE DATABASE importdata
            CREATE TABLE sink (id I NULL, qty I, extra I DEFAULT 72)
            Check.True(CursorSetProp("Buffering", mode))
            APPEND FROM feeder
            Check.Equal(2, (INT)_TALLY)
            ReopenSink(mode)
            Check.Equal(2, (INT)RecCount())
            FOR VAR row := 1 TO 2
                DbGoTo(row)
                Check.Equal(111 * row, (INT)FieldGet(1))
                Check.Equal(IIF(row == 1, 12, -14), (INT)FieldGet(2))
                Check.Equal(72, (INT)FieldGet(3))
            NEXT
        }, FALSE)

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD AppendFromDbfRequiredColumn(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE feeder FREE (id I NULL)
            INSERT INTO feeder VALUES (111)
            INSERT INTO feeder VALUES (.NULL.)
            USE
            CREATE TABLE sink FREE (id I NOT NULL)
            Check.True(CursorSetProp("Buffering", mode))
            Check.Equal(1581u, Check.ThrowsAny<Error>((Action){ =>
                APPEND FROM feeder
            }):SubCode)
            Check.Equal(1, (INT)_TALLY)
            Check.True(Eof())
            Check.Equal(2, FoxRecNo())
            ReopenSink(mode)
            Check.Equal(1, (INT)RecCount())
            Check.Equal(111, (INT)FieldGet(1))
        }, FALSE)

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD AppendFromDbfDeletedRow(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            SET DELETED OFF
            CREATE TABLE feeder FREE (id I, qty I)
            INSERT INTO feeder VALUES (7, 111)
            DELETE
            USE
            CREATE DATABASE importdata
            CREATE TABLE sink (id I, qty I CHECK qty > 200)
            INSERT INTO sink VALUES (7, 222)
            INDEX ON id TAG byid FOR !DELETED() CANDIDATE
            Check.True(CursorSetProp("Buffering", mode))
            APPEND FROM feeder
            Check.Equal(1, (INT)_TALLY)
            Check.True(Deleted())
            IF mode == 5
                Check.Equal("344", (STRING)GetFldState(-1))
            ENDIF
            ReopenSink(mode)
            Check.Equal(2, (INT)RecCount())
            SET ORDER TO byid
            Check.True(DbSeek(7))
            Check.Equal(1, FoxRecNo())
            Check.False(Deleted())
            Check.Equal(222, (INT)FieldGet(2))
            SKIP
            Check.True(Eof())
            GO 2
            Check.True(Deleted())
            Check.Equal(111, (INT)FieldGet(2))
        }, FALSE)

    [Theory, InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD AppendFromDbfMissingFile(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE sink FREE (id I)
            INSERT INTO sink VALUES (1)
            Check.True(CursorSetProp("Buffering", mode))
            REPLACE id WITH 2
            _TALLY := 8
            Check.ThrowsAny<Error>((Action){ =>
                APPEND FROM missing
            })
            Check.Equal(8, (INT)_TALLY)
            Check.Equal(IIF(mode < 4, 0, 1), TableRevert(TRUE))
            Check.Equal(IIF(mode < 4, 2, 1), (INT)FieldGet(1))
        }, FALSE)

    [Theory, InlineData(1), InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD AppendFromCsv(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            System.IO.File.WriteAllText(Path.Combine(SetDefault(), "feeder.csv"), e"id,qty\r\n1,11\r\n2,22\r\n")
            CREATE TABLE sink FREE (id I, qty I)
            INSERT INTO sink VALUES (9, 10)
            Check.True(CursorSetProp("Buffering", mode))
            APPEND FROM feeder TYPE CSV
            Check.Equal("SINK", Alias():ToUpperInvariant())
            Check.Equal(2, (INT)_TALLY)
            Check.Equal(3, (INT)RecCount())
            Check.Equal(IIF(mode >= 4, -2, 3), FoxRecNo())
            Check.Equal(2, (INT)FieldGet(1))
            Check.Equal(22, (INT)FieldGet(2))
            IF mode != 1
                Check.Equal(IIF(mode >= 4, 2, 0), TableRevert(TRUE))
            ENDIF
            Check.Equal(IIF(mode >= 4, 1, 3), (INT)RecCount())
        }, FALSE)

    [Theory, InlineData(3, FALSE), InlineData(3, TRUE), InlineData(5, FALSE), InlineData(5, TRUE)];
    METHOD AppendFromPreservesInvalidEdit(mode AS INT, csv AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            IF csv
                System.IO.File.WriteAllText(Path.Combine(SetDefault(), "feeder.csv"), e"id,notes\r\n2,def\r\n")
                CREATE TABLE sink FREE (id I, notes C(8))
            ELSE
                CREATE TABLE feeder FREE (id I, notes M)
                INSERT INTO feeder VALUES (2, "def")
                USE
                CREATE TABLE sink FREE (id I, notes M)
            ENDIF
            INSERT INTO sink VALUES (4, "z")
            INSERT INTO sink VALUES (5, "x")
            INDEX ON id TAG byid CANDIDATE
            Check.True(CursorSetProp("Buffering", mode))
            GO 2
            REPLACE id WITH 4, notes WITH "pending"
            _TALLY := 8
            Check.Equal(1884u, Check.ThrowsAny<Error>((Action){ =>
                IF csv
                    APPEND FROM feeder TYPE CSV
                ELSE
                    APPEND FROM feeder
                ENDIF
            }):SubCode)
            Check.Equal("SINK", Alias():ToUpperInvariant())
            Check.Equal(2, (INT)RecCount())
            Check.Equal(2, FoxRecNo())
            TRY
                Check.Equal(8, (INT)_TALLY)
                IF !csv
                    Check.Equal(1884u, Check.ThrowsAny<Error>((Action){ =>
                        APPEND FROM feeder FOR .F.
                    }):SubCode)
                    Check.Equal(8, (INT)_TALLY)
                ENDIF
                LOCAL ARRAY values[2]
                values[1] := 7
                values[2] := "new"
                Check.Equal(1884u, Check.ThrowsAny<Error>((Action){ =>
                    APPEND FROM ARRAY values
                }):SubCode)
                Check.Equal(2, (INT)RecCount())
                Check.Equal(2, FoxRecNo())
                CheckRow(4, "pending")
            FINALLY
                Check.Equal(1, TableRevert(TRUE))
            END TRY
            CheckRow(5, "x")
            USE
            USE sink EXCLUSIVE
            GO 2
            CheckRow(5, "x")
        }, FALSE)

    [Theory, InlineData(1, FALSE), InlineData(1, TRUE), InlineData(3, FALSE), ;
        InlineData(3, TRUE), InlineData(5, FALSE), InlineData(5, TRUE)];
    METHOD AppendFromStopsAtDuplicate(mode AS INT, lastRow AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE feeder FREE (id I, notes M)
            INSERT INTO feeder VALUES (2, "def")
            INSERT INTO feeder VALUES (4, "abc")
            IF !lastRow
                INSERT INTO feeder VALUES (1, "later")
            ENDIF
            USE
            CREATE TABLE sink FREE (id I, notes M)
            INSERT INTO sink VALUES (4, "z")
            INDEX ON id TAG byid CANDIDATE
            Check.True(CursorSetProp("Buffering", mode))
            REPLACE notes WITH "pending"
            Check.Equal(1884u, Check.ThrowsAny<Error>((Action){ =>
                APPEND FROM feeder
            }):SubCode)
            Check.Equal("SINK", Alias():ToUpperInvariant())
            Check.Equal(2, (INT)RecCount())
            Check.True(Eof())
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(3, FoxRecNo())
            GO 1
            CheckRow(4, "pending")
            IF mode > 1
                Check.Equal(IIF(mode >= 4, "112", "111"), (STRING)GetFldState(-1))
            ENDIF
            ReopenSink(mode)
            Check.Equal(2, (INT)RecCount())
            GO 2
            CheckRow(2, "def")
        }, FALSE)

    [Theory, InlineData(1), InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD CsvFilterUsesDestination(mode AS INT) AS VOID
        FIELD id, qty
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            System.IO.File.WriteAllText(Path.Combine(SetDefault(), "feeder.csv"), e"id,qty\r\n1,11\r\n2,22\r\n3,33\r\n")
            CREATE TABLE sink FREE (id I AUTOINC NEXTVALUE 40 STEP 2, qty I)
            Check.True(CursorSetProp("Buffering", mode))
            APPEND FROM feeder FOR (id >= 42 .AND. qty < 33 .AND. CursorGetProp("Buffering") == mode) TYPE CSV
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(1, (INT)RecCount())
            Check.Equal(IIF(mode >= 4, -1, 1), FoxRecNo())
            Check.Equal(42, (INT)FieldGet(1))
            Check.Equal(22, (INT)FieldGet(2))
            APPEND FROM feeder FOR .F. TYPE CSV
            Check.Equal(0, (INT)_TALLY)
            Check.Equal(IIF(mode >= 4, -1, 1), FoxRecNo())
            Check.Equal(42, (INT)FieldGet(1))
            ReopenSink(mode)
            Check.Equal(1, (INT)RecCount())
            Check.Equal(42, (INT)FieldGet(1))
            APPEND BLANK
            Check.Equal(52, (INT)FieldGet(1))
        }, FALSE)

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD CsvRejectedRecordsReusePosition(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            System.IO.File.WriteAllText(Path.Combine(SetDefault(), "feeder.csv"), e"id\r\n1\r\n2\r\n")
            CREATE CURSOR edits (id I)
            Check.True(CursorSetProp("Buffering", mode))
            APPEND FROM feeder FOR FoxRecNo() > 1 TYPE CSV
            Check.Equal(0, (INT)_TALLY)
            Check.Equal(0, (INT)RecCount())
            Check.True(Eof())
            Check.False(Bof())
            APPEND BLANK
            Check.Equal(IIF(mode >= 4, -1, 1), FoxRecNo())
            IF mode > 1
                Check.Equal(1, TableRevert(TRUE))
            ENDIF
        }, FALSE)

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD DbfFilterReservesGeneratedKeys(mode AS INT) AS VOID
        FIELD qty
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE feeder FREE (id I, qty I)
            INSERT INTO feeder VALUES (1, 11)
            INSERT INTO feeder VALUES (2, 22)
            INSERT INTO feeder VALUES (3, 33)
            USE
            CREATE TABLE sink FREE (id I AUTOINC NEXTVALUE 40 STEP 2, qty I)
            Check.True(CursorSetProp("Buffering", mode))
            APPEND FROM feeder FIELDS qty FOR qty <> 22
            Check.Equal(2, (INT)_TALLY)
            Check.Equal(44, (INT)FieldGet(1))
            Check.Equal(33, (INT)FieldGet(2))
            APPEND FROM feeder FIELDS qty FOR .F.
            Check.Equal(0, (INT)_TALLY)
            ReopenSink(mode)
            Check.Equal(2, (INT)RecCount())
            Check.Equal(40, (INT)FieldGet(1))
            GO 2
            Check.Equal(44, (INT)FieldGet(1))
            APPEND BLANK
            Check.Equal(52, (INT)FieldGet(1))
        }, FALSE)

    [Theory, InlineData(1, FALSE), InlineData(1, TRUE), InlineData(3, FALSE), ;
        InlineData(3, TRUE), InlineData(5, FALSE), InlineData(5, TRUE)];
    METHOD InvalidImportRowLeavesEof(mode AS INT, csv AS LOGIC) AS VOID
        FIELD qty
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            IF csv
                System.IO.File.WriteAllText(Path.Combine(SetDefault(), "feeder.csv"), e"id,qty\r\n1,11\r\n2,-5\r\n3,33\r\n")
            ELSE
                CREATE TABLE feeder FREE (id I, qty I)
                INSERT INTO feeder VALUES (1, 11)
                INSERT INTO feeder VALUES (2, -5)
                INSERT INTO feeder VALUES (3, 33)
                USE
            ENDIF
            CREATE CURSOR edits (id I, qty I CHECK qty > 0)
            INSERT INTO edits VALUES (9, 10)
            Check.True(CursorSetProp("Buffering", mode))
            _TALLY := 8
            Check.Equal(1582u, Check.ThrowsAny<Error>((Action){ =>
                IF csv
                    APPEND FROM feeder FOR qty > 0 TYPE CSV
                ELSE
                    APPEND FROM feeder
                ENDIF
            }):SubCode)
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(2, (INT)RecCount())
            Check.Equal(3, FoxRecNo())
            Check.True(Eof())
            Check.Equal("EDITS", Upper(Alias()))
            GO 2
            Check.Equal(11, (INT)FieldGet(2))
            IF mode > 1
                Check.Equal(IIF(mode >= 4, 1, 0), TableRevert(TRUE))
            ENDIF
        }, FALSE)

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD FileFilterPreflightAndPosition(mode AS INT) AS VOID
        FIELD id, qty
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE feeder FREE (id I, qty I)
            INSERT INTO feeder VALUES (1, 11)
            INSERT INTO feeder VALUES (2, 22)
            USE
            System.IO.File.WriteAllText(Path.Combine(SetDefault(), "feeder.csv"), e"id,qty\r\n1,11\r\n2,22\r\n")
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (2, 222)
            INSERT INTO edits VALUES (4, 444)
            INDEX ON id TAG idx CANDIDATE
            Check.True(CursorSetProp("Buffering", mode))
            GO TOP
            _TALLY := 8
            Check.Equal(1127u, Check.ThrowsAny<Error>((Action){ =>
                APPEND FROM missing FOR qty
            }):SubCode)
            Check.Equal(1127u, Check.ThrowsAny<Error>((Action){ =>
                APPEND FROM feeder FOR qty TYPE CSV
            }):SubCode)
            Check.Equal(8, (INT)_TALLY)
            Check.Equal(1, FoxRecNo())
            APPEND FROM feeder FOR .F.
            Check.Equal(0, (INT)_TALLY)
            Check.Equal(2, FoxRecNo())
            GO TOP
            APPEND FROM feeder FOR .F. TYPE CSV
            Check.Equal(0, (INT)_TALLY)
            Check.Equal(2, FoxRecNo())
            GO TOP
            Check.Equal(1127u, Check.ThrowsAny<Error>((Action){ =>
                APPEND FROM feeder FOR IIF(id == 2, .T., 22) TYPE CSV
            }):SubCode)
            Check.True(Eof())
            Check.Equal(0, (INT)_TALLY)
            Check.Equal(2, (INT)RecCount())
            APPEND FROM feeder FOR id <> 2 TYPE CSV
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(1, (INT)FieldGet(1))
            Check.Equal(3, (INT)RecCount())
            IF mode > 1
                Check.True(TableUpdate(1))
            ENDIF
        }, FALSE)

    [Theory, InlineData(1), InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD FilteredArraySkipsMiddleRow(mode AS INT) AS VOID
        FIELD id
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (9, 10)
            Check.True(CursorSetProp("Buffering", mode))
            LOCAL ARRAY rows[3,2]
            FOR VAR i := 1 TO 3
                rows[i,1] := i
                rows[i,2] := 11 * i
            NEXT
            APPEND FROM ARRAY rows FOR (id <> 2 .AND. CursorGetProp("Buffering") == mode)
            Check.Equal(2, (INT)_TALLY)
            Check.Equal(mode, (INT)CursorGetProp("Buffering"))
            Check.Equal(3, (INT)RecCount())
            Check.Equal(IIF(mode >= 4, -2, 3), FoxRecNo())
            IF mode != 1
                Check.True(TableUpdate(1))
            ENDIF
            GO 2
            Check.Equal(1, (INT)FieldGet(1))
            Check.Equal(11, (INT)FieldGet(2))
            GO 3
            Check.Equal(3, (INT)FieldGet(1))
            Check.Equal(33, (INT)FieldGet(2))
        }, FALSE)

    [Theory, InlineData(3, 0), InlineData(3, 1), InlineData(3, 2), InlineData(3, 3)];
    [InlineData(5, 0), InlineData(5, 1), InlineData(5, 2), InlineData(5, 3)];
    METHOD AppendFromArray(mode AS INT, selection AS INT) AS VOID
        FIELD id
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (9, 10)
            Check.True(CursorSetProp("Buffering", mode))
            REPLACE qty WITH 90
            LOCAL ARRAY rows[2,2]
            rows[1,1] := 1
            rows[1,2] := 11
            rows[2,1] := 2
            rows[2,2] := 22
            DO CASE
            CASE selection == 0
                APPEND FROM ARRAY rows FOR .F.
            CASE selection == 1
                APPEND FROM ARRAY rows FOR id = 1
            CASE selection == 2
                APPEND FROM ARRAY rows FOR id = 2
            OTHERWISE
                APPEND FROM ARRAY rows
            ENDCASE
            VAR accepted := IIF(selection == 3, 2, IIF(selection == 0, 0, 1))
            Check.Equal(accepted, (INT)_TALLY)
            Check.Equal(1 + accepted, (INT)RecCount())
            IF selection < 2
                Check.True(Eof())
                Check.Equal(2 + accepted, FoxRecNo())
            ELSE
                Check.Equal(IIF(mode >= 4, -accepted, 1 + accepted), FoxRecNo())
                Check.Equal(2, (INT)FieldGet(1))
                Check.Equal(22, (INT)FieldGet(2))
                Check.Equal("344", (STRING)GetFldState(-1))
            ENDIF
            // Array imports keep the last accepted row pending unless a later row was filtered.
            VAR pending := IIF(mode >= 4, 1 + accepted, IIF(selection < 2, 0, 1))
            Check.Equal(pending, TableRevert(TRUE))
            Check.Equal(IIF(mode >= 4, 1, 1 + accepted - pending), (INT)RecCount())
            GO TOP
            Check.Equal(IIF(mode >= 4, 10, 90), (INT)FieldGet(2))
            IF (INT)RecCount() > 1
                GO 2
                Check.Equal(1, (INT)FieldGet(1))
                Check.Equal(11, (INT)FieldGet(2))
            ENDIF
        }, FALSE)
END CLASS
END NAMESPACE
