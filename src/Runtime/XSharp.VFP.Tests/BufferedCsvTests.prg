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
