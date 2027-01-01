USING System
USING System.IO
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests

[Trait("Suite", "EmbeddedSQL")];
CLASS BufferedCsvTests

    PRIVATE STATIC METHOD WriteCsv(contents AS STRING) AS VOID
        System.IO.File.WriteAllText(Path.Combine(SetDefault(), "feeder.csv"), contents)

    PRIVATE STATIC METHOD CheckRow(key AS INT, qty AS INT) AS VOID
        Check.Equal(key, (INT)FieldGet(1))
        Check.Equal(qty, (INT)FieldGet(2))

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD NoData(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE sink FREE (id I, qty I)
            INSERT INTO sink VALUES (9, 99)
            Check.True(CursorSetProp("Buffering", mode))
            WriteCsv("")
            _TALLY := 8
            Check.Equal(47u, Check.ThrowsAny<Error>((Action){ =>
                APPEND FROM feeder TYPE CSV
            }):SubCode)
            Check.Equal(8, (INT)_TALLY)
            Check.Equal("SINK", Alias():ToUpperInvariant())
            WriteCsv(e"id,qty\r\n")
            APPEND FROM feeder TYPE CSV
            Check.Equal(0, (INT)_TALLY)
            WriteCsv("id")
            APPEND FROM feeder FIELDS id TYPE CSV
            Check.Equal(0, (INT)_TALLY)
            Check.Equal(1, (INT)RecCount())
            Check.Equal(1, FoxRecNo())
            CheckRow(9, 99)
            IF mode > 1
                Check.Equal(0, TableRevert(TRUE))
            ENDIF
        }, FALSE)

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD VariableWidthRecords(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            WriteCsv(e"id,qty,active\r\n11,111,T\r\n22\r\n\r\n33,333,F,extra\r\n44,,T\r\n55,555,")
            CREATE TABLE sink FREE (id I, qty I, active L)
            Check.True(CursorSetProp("Buffering", mode))
            APPEND FROM feeder TYPE CSV
            Check.Equal(6, (INT)_TALLY)
            Check.Equal(6, (INT)RecCount())
            Check.Equal(IIF(mode == 5, -6, 6), FoxRecNo())
            CheckRow(55, 555)
            Check.False((LOGIC)FieldGet(3))
            IF mode > 1
                Check.Equal(IIF(mode == 5, "3443", "1111"), (STRING)GetFldState(-1))
            ENDIF
            GO TOP
            CheckRow(11, 111)
            Check.True((LOGIC)FieldGet(3))
            SKIP
            CheckRow(22, 0)
            Check.False((LOGIC)FieldGet(3))
            IF mode == 5
                Check.Equal("3433", (STRING)GetFldState(-1))
            ENDIF
            SKIP
            CheckRow(0, 0)
            Check.False((LOGIC)FieldGet(3))
            IF mode == 5
                Check.Equal("3333", (STRING)GetFldState(-1))
            ENDIF
            SKIP
            CheckRow(33, 333)
            Check.False((LOGIC)FieldGet(3))
            SKIP
            CheckRow(44, 0)
            Check.True((LOGIC)FieldGet(3))
            IF mode == 5
                Check.Equal("3444", (STRING)GetFldState(-1))
            ENDIF
            IF mode > 1
                Check.Equal(IIF(mode == 5, 6, 0), TableRevert(TRUE))
            ENDIF
            Check.Equal(IIF(mode == 5, 0, 6), (INT)RecCount())
        }, FALSE)

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD SingleColumn(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE sink FREE (id I, qty I)
            Check.True(CursorSetProp("Buffering", mode))
            FOREACH VAR eol IN <STRING>{e"\r\n", e"\n", e"\r"}
                WriteCsv("id" + eol + "11" + eol + "22" + eol)
                APPEND FROM feeder FIELDS id TYPE CSV
                Check.Equal(2, (INT)_TALLY)
                CheckRow(22, 0)
            NEXT
            WriteCsv(e"id\r\n33\r\n44" + Chr(26))
            APPEND FROM feeder FIELDS id TYPE CSV
            Check.Equal(2, (INT)_TALLY)
            CheckRow(44, 0)
            Check.Equal(8, (INT)RecCount())
            IF mode > 1
                Check.True(TableUpdate(1))
            ENDIF
            GO TOP
            CheckRow(11, 0)
        }, FALSE)

    PRIVATE STATIC METHOD CheckTextRow(aa AS STRING, qty AS INT) AS VOID
        Check.Equal(aa, ((STRING)FieldGet(1)):TrimEnd())
        Check.Equal(qty, (INT)FieldGet(2))

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD QuotesAndIntegers(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE sink FREE (aa C(30), qty I)
            Check.True(CursorSetProp("Buffering", mode))
            WriteCsv(String.Join(e"\r\n", <STRING>{"aa,qty", '"a""b",5.9', 'foo"bar",-1.7', ;
                '"fox,pro",9e2', 'foo"bar,12.5x', '  "abc",invalid', '"","-8.5"', "oob,2147483648", '"unfinished,7'}))
            APPEND FROM feeder TYPE CSV
            Check.Equal(8, (INT)_TALLY)
            IF mode == 5
                Check.Equal("343", (STRING)GetFldState(-1))
            ENDIF
            IF mode > 1
                Check.True(TableUpdate(1))
            ENDIF
            GO 1
            CheckTextRow('a""b', 5)
            GO 2
            CheckTextRow('foo"bar"', -1)
            GO 3
            CheckTextRow("fox,pro", 900)
            GO 4
            CheckTextRow('foo"bar', 12)
            GO 5
            CheckTextRow("abc", 0)
            GO 6
            CheckTextRow("", -8)
            GO 7
            CheckTextRow("oob", Int32.MinValue)
            GO 8
            CheckTextRow("unfinished,7", 0)
        }, FALSE)

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD MissingColumnsStayBlank(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE CURSOR sink (id I, qty I DEFAULT 98)
            Check.True(CursorSetProp("Buffering", mode))
            WriteCsv(e"id,qty\r\n1,42\r\n2,\r\n3\r\n" + '4,""')
            APPEND FROM feeder TYPE CSV
            Check.Equal(4, (INT)_TALLY)
            GO TOP
            CheckRow(1, 42)
            SKIP
            CheckRow(2, 0)
            IF mode == 5
                Check.Equal("343", (STRING)GetFldState(-1))
            ENDIF
            SKIP
            CheckRow(3, 0)
            IF mode == 5
                Check.Equal("343", (STRING)GetFldState(-1))
            ENDIF
            SKIP
            CheckRow(4, 0)
            IF mode == 5
                Check.Equal("344", (STRING)GetFldState(-1))
            ENDIF
            WriteCsv(e"id,qty\r\n5,55\r\n")
            APPEND FROM feeder FIELDS id TYPE CSV
            CheckRow(5, 0)
            IF mode == 5
                Check.Equal("343", (STRING)GetFldState(-1))
            ENDIF
            IF mode > 1
                Check.True(TableUpdate(1))
            ENDIF
            APPEND BLANK
            CheckRow(0, 98)
        }, FALSE)

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD NumericPrefixesAndFilter(mode AS INT) AS VOID
        FIELD amount
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE sink FREE (id I, amount N(10,3), cost B, weight F(10,3), price Y)
            Check.True(CursorSetProp("Buffering", mode))
            WriteCsv(e"id,amount,cost,weight,price\r\n1,1e2,1e2,1e2,1e2\r\n2,2E-1,2E-1,2E-1,$12.50\r\n" + ;
                e"3,1.25e+2,33kg,-.75,-1.23459\r\n4,invalid,invalid,invalid,invalid\r\n")
            APPEND FROM feeder TYPE CSV
            Check.Equal(4, (INT)_TALLY)
            APPEND FROM feeder FOR amount > 50 TYPE CSV
            Check.Equal(2, (INT)_TALLY)
            Check.Equal(IIF(mode == 5, -6, 6), FoxRecNo())
            IF mode > 1
                Check.True(TableUpdate(1))
            ENDIF
            USE
            USE sink EXCLUSIVE
            Check.Equal(6, (INT)RecCount())
            Check.Equal((REAL8)100, (REAL8)FieldGet(2))
            Check.Equal((REAL8)100, (REAL8)FieldGet(3))
            Check.Equal((REAL8)100, (REAL8)FieldGet(4))
            Check.Equal((REAL8)1, (REAL8)FieldGet(5))
            GO 2
            FOR VAR pos := 2 TO 4
                Check.Equal((REAL8)0.2, (REAL8)FieldGet(pos))
            NEXT
            Check.Equal((REAL8)12.50, (REAL8)FieldGet(5))
            GO 3
            Check.Equal((REAL8)125, (REAL8)FieldGet(2))
            Check.Equal((REAL8)33, (REAL8)FieldGet(3))
            Check.Equal((REAL8)-0.75, (REAL8)FieldGet(4))
            Check.Equal((REAL8)-1.2346, (REAL8)FieldGet(5))
            GO 4
            FOR VAR pos := 2 TO 5
                Check.Equal((REAL8)0, (REAL8)FieldGet(pos))
            NEXT
            GO 5
            Check.Equal(1, (INT)FieldGet(1))
            GO 6
            Check.Equal(3, (INT)FieldGet(1))
        }, FALSE)

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD CsvDates(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            VAR oldFormat := SetDateFormat("MM/DD/YYYY")
            VAR oldEpoch := SetEpoch(1950)
            TRY
                CREATE TABLE sink FREE (id I, dayval D, stamp T)
                Check.True(CursorSetProp("Buffering", mode))
                WriteCsv(e"id,dayval,stamp\r\n1,20230304,20230304131415\r\n2,02/14/2024,02/14/2024 11:24:30 PM\r\n" + ;
                    e"3,20230399,20230304\r\n4,00000000,02/29/2024 24:00\r\n5,20230229,20230229090000\r\n" + ;
                    e"6,2/4/24,2/4/24 08:35\r\n7,invalid,invalid\r\n")
                _TALLY := 8
                APPEND FROM feeder TYPE CSV
                Check.Equal(7, (INT)_TALLY)
                Check.Equal(IIF(mode == 5, -7, 7), FoxRecNo())
                IF mode == 5
                    Check.Equal("3444", (STRING)GetFldState(-1))
                ENDIF
                IF mode > 1
                    Check.True(TableUpdate(1))
                ENDIF
                USE
                USE sink EXCLUSIVE
                Check.Equal(7, (INT)RecCount())
                Check.Equal("20230304", DToS(FieldGet(2)))
                Check.Equal(DateTime{2023,3,4,13,14,15}, (DateTime)FieldGet(3))
                GO 2
                Check.Equal("20240214", DToS(FieldGet(2)))
                Check.Equal(DateTime{2024,2,14,23,24,30}, (DateTime)FieldGet(3))
                FOREACH VAR row IN <INT>{3, 4, 5, 7}
                    DbGoTo(row)
                    Check.True(Empty(FieldGet(2)))
                    Check.True(Empty(FieldGet(3)))
                NEXT
                GO 6
                Check.Equal("00240204", DToS(FieldGet(2)))
                Check.Equal(DateTime{2024,2,4,8,35,0}, (DateTime)FieldGet(3))
            FINALLY
                SetDateFormat(oldFormat)
                SetEpoch(oldEpoch)
            END TRY
        }, FALSE)

    [Fact];
    METHOD CsvDateOrderAndEpoch() AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            VAR oldFormat := SetDateFormat("DD/MM/YYYY")
            VAR oldEpoch := SetEpoch(1950)
            TRY
                CREATE CURSOR edits (dayval D, stamp T)
                Check.True(CursorSetProp("Buffering", 5))
                WriteCsv(e"dayval,stamp\r\n02/03/2024,02/03/2024 13:15:12\r\n2/3/49,2/3/49\r\n2/3/50,2/3/50\r\n")
                APPEND FROM feeder TYPE CSV
                GO TOP
                Check.Equal("20240203", DToS(FieldGet(1)))
                Check.Equal(DateTime{2024,3,2,13,15,12}, (DateTime)FieldGet(2))
                SKIP
                Check.Equal(DateTime{2049,3,2}, (DateTime)FieldGet(2))
                SKIP
                Check.Equal(DateTime{1950,3,2}, (DateTime)FieldGet(2))
                SetDateFormat("YYYY/MM/DD")
                WriteCsv(e"dayval,stamp\r\n02/29/2024,2024/02/29 12:45\r\n")
                APPEND FROM feeder TYPE CSV
                Check.Equal("20240229", DToS(FieldGet(1)))
                Check.Equal(DateTime{2024,2,29,12,45,0}, (DateTime)FieldGet(2))
                Check.Equal(4, TableRevert(TRUE))
            FINALLY
                SetDateFormat(oldFormat)
                SetEpoch(oldEpoch)
            END TRY
        }, FALSE)

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD GeneratedColumn(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            WriteCsv(e"id,qty\r\n11,111\r\n22,222\r\n")
            CREATE TABLE sink FREE (id I AUTOINC NEXTVALUE 40 STEP 2, qty I)
            INSERT INTO sink (qty) VALUES (9)
            Check.True(CursorSetProp("AutoIncError", TRUE))
            Check.True(CursorSetProp("Buffering", mode))
            APPEND FROM feeder TYPE CSV
            Check.Equal(2, (INT)_TALLY)
            CheckRow(44, 222)
            APPEND FROM feeder FIELDS qty TYPE CSV
            Check.Equal(2, (INT)_TALLY)
            CheckRow(48, 22)
            IF mode > 1
                Check.Equal(IIF(mode == 5, "344", "111"), (STRING)GetFldState(-1))
                Check.True(TableUpdate(1))
            ENDIF
            GO 2
            CheckRow(42, 111)
            GO 4
            CheckRow(46, 11)
        }, FALSE)

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD MemoColumn(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            WriteCsv(e"id,qty\r\n11,111\r\n22,222\r\n")
            CREATE TABLE sink FREE (id I, notes M, qty I)
            Check.True(CursorSetProp("Buffering", mode))
            APPEND FROM feeder TYPE CSV
            Check.Equal(2, (INT)_TALLY)
            Check.Equal(22, (INT)FieldGet(1))
            Check.Equal("", (STRING)FieldGet(2))
            Check.Equal(222, (INT)FieldGet(3))
            IF mode > 1
                Check.Equal(IIF(mode == 5, "3434", "1111"), (STRING)GetFldState(-1))
                Check.True(TableUpdate(1))
            ENDIF
            GO TOP
            Check.Equal(11, (INT)FieldGet(1))
            Check.Equal("", (STRING)FieldGet(2))
            Check.Equal(111, (INT)FieldGet(3))
        }, FALSE)
END CLASS
END NAMESPACE
