USING System
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests

[Trait("Suite", "EmbeddedSQL")];
CLASS BufferedArrayImportTests

    [Theory, InlineData(1, 1), InlineData(1, 2), InlineData(1, 3)];
    [InlineData(3, 1), InlineData(3, 2), InlineData(3, 3)];
    [InlineData(5, 1), InlineData(5, 2), InlineData(5, 3)];
    METHOD CandidateRejection(mode AS INT, duplicate AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (9, 10)
            INDEX ON id TAG idx CANDIDATE
            Check.True(CursorSetProp("Buffering", mode))
            REPLACE qty WITH 90
            LOCAL ARRAY rows[3,2]
            FOR VAR i := 1 TO 3
                rows[i,1] := IIF(i == duplicate, 9, i)
                rows[i,2] := 11 * i
            NEXT
            _TALLY := 8
            IF mode == 1 .OR. duplicate < 3
                Check.Equal(1884u, Check.ThrowsAny<Error>((Action){ =>
                    APPEND FROM ARRAY rows
                }):SubCode)
                // VFP counts the rejected row before discarding it.
                Check.Equal(duplicate, (INT)_TALLY)
                Check.Equal(duplicate, (INT)RecCount())
                Check.True(Eof())
                Check.Equal(duplicate + 1, FoxRecNo())
                IF duplicate == 2
                    GO TOP
                    Check.Equal(1, (INT)FieldGet(1))
                    Check.Equal(11, (INT)FieldGet(2))
                ENDIF
                IF mode > 1
                    Check.Equal(IIF(mode == 5, duplicate, 0), TableRevert(TRUE))
                ENDIF
            ELSE
                // The final row is still editable until movement or submission.
                APPEND FROM ARRAY rows
                Check.Equal(3, (INT)_TALLY)
                Check.Equal(4, (INT)RecCount())
                Check.Equal(IIF(mode == 5, -3, 4), FoxRecNo())
                Check.Equal("344", (STRING)GetFldState(-1))
                Check.Equal(9, (INT)FieldGet(1))
                Check.Equal(33, (INT)FieldGet(2))
                Check.False(TableUpdate(1))
                LOCAL ARRAY errors[1]
                Check.Equal(1, (INT)AError(errors))
                Check.Equal(1884, (INT)errors[1])
                Check.Equal(IIF(mode == 5, 4, 1), TableRevert(TRUE))
            ENDIF
            GO 1
            Check.Equal(IIF(mode == 5, 10, 90), (INT)FieldGet(2))
        }, FALSE)

    [Theory, InlineData(3), InlineData(5)];
    METHOD FilteredDuplicate(mode AS INT) AS VOID
        FIELD id
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (9)
            INDEX ON id TAG idx CANDIDATE
            Check.True(CursorSetProp("Buffering", mode))
            LOCAL ARRAY rows[3,1]
            rows[1,1] := 1
            rows[2,1] := 9
            rows[3,1] := 3
            APPEND FROM ARRAY rows FOR id <> 9
            Check.Equal(2, (INT)_TALLY)
            Check.Equal(3, (INT)RecCount())
            Check.Equal(IIF(mode == 5, -2, 3), FoxRecNo())
            Check.Equal(3, (INT)FieldGet(1))
            Check.True(TableUpdate(1))
            Check.True(DbSeek(1))
            Check.True(DbSeek(3))
            Check.True(DbSeek(9))
            Check.Equal(1, FoxRecNo())
        }, FALSE)

    [Theory, InlineData(3), InlineData(5)];
    METHOD OmittedFieldsStayBlank(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE CURSOR edits (id I, qty I, extra I DEFAULT 72)
            Check.True(CursorSetProp("Buffering", mode))
            LOCAL ARRAY singleRow[2]
            singleRow[1] := 3
            singleRow[2] := 42
            APPEND FROM ARRAY singleRow
            Check.Equal(1, (INT)_TALLY)
            Check.Equal("3443", (STRING)GetFldState(-1))
            Check.Equal(0, (INT)FieldGet(3))
            LOCAL ARRAY rows[2,2]
            rows[1,1] := 4
            rows[1,2] := "txt"
            rows[2,1] := 5
            rows[2,2] := "55"
            APPEND FROM ARRAY rows
            Check.Equal(2, (INT)_TALLY)
            Check.Equal("3443", (STRING)GetFldState(-1))
            Check.True(TableUpdate(1))
            Check.Equal(3, (INT)RecCount())
            GO 1
            Check.Equal(3, (INT)FieldGet(1))
            Check.Equal(42, (INT)FieldGet(2))
            GO 2
            Check.Equal(4, (INT)FieldGet(1))
            Check.Equal(0, (INT)FieldGet(2))
            GO 3
            Check.Equal(5, (INT)FieldGet(1))
            Check.Equal(55, (INT)FieldGet(2))
            Check.Equal(0, (INT)FieldGet(3))
            APPEND BLANK
            Check.Equal(72, (INT)FieldGet(3))
            Check.Equal(1, TableRevert())
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD NullableMemoDoesNotConsumeValue(explicitFields AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE CURSOR edits (id I, note M NULL, qty I)
            Check.True(CursorSetProp("Buffering", 5))
            LOCAL ARRAY values[3]
            values[1] := 4
            values[2] := "55"
            values[3] := 77
            IF explicitFields
                APPEND FROM ARRAY values FIELDS qty, note, id
            ELSE
                APPEND FROM ARRAY values
            ENDIF
            Check.Equal(1, (INT)_TALLY)
            Check.Equal("3434", (STRING)GetFldState(-1))
            Check.Equal(IIF(explicitFields, 55, 4), (INT)FieldGet(1))
            Check.Equal("", (STRING)FieldGet(2))
            Check.Equal(IIF(explicitFields, 4, 55), (INT)FieldGet(3))
            Check.True(TableUpdate(1))
            GO TOP
            Check.Equal("", (STRING)FieldGet(2))
        }, FALSE)

    [Fact];
    METHOD ConvertedValues() AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE CURSOR edits (aa I, bb I, cc I, dd I, ee C(10), ff C(10))
            Check.True(CursorSetProp("Buffering", 5))
            LOCAL ARRAY values[6]
            values[1] := -1.7
            values[2] := "45.8"
            values[3] := "123hello"
            values[4] := TRUE
            values[5] := 45.675
            values[6] := FALSE
            APPEND FROM ARRAY values
            Check.Equal("3444344", (STRING)GetFldState(-1))
            Check.True(TableUpdate(1))
            GO TOP
            Check.Equal(-1, (INT)FieldGet(1))
            Check.Equal(45, (INT)FieldGet(2))
            Check.Equal(123, (INT)FieldGet(3))
            Check.Equal(0, (INT)FieldGet(4))
            Check.Equal("        45", (STRING)FieldGet(5))
            Check.Equal("F         ", (STRING)FieldGet(6))
        }, FALSE)

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD RejectNull(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE CURSOR edits (id I, qty I NOT NULL)
            Check.True(CursorSetProp("Buffering", mode))
            LOCAL ARRAY values[2]
            values[1] := 12
            values[2] := DBNull.Value
            _TALLY := 8
            Check.Equal(1581u, Check.ThrowsAny<Error>((Action){ =>
                APPEND FROM ARRAY values
            }):SubCode)
            Check.Equal(0, (INT)_TALLY)
            Check.Equal(0, (INT)RecCount())
            Check.True(Eof())
            Check.Equal(1, FoxRecNo())
        }, FALSE)

    [Theory, InlineData(3), InlineData(5)];
    METHOD ReadOnlyAutoIncrement(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE CURSOR edits (id I AUTOINC NEXTVALUE 40 STEP 2, qty I)
            Check.True(CursorSetProp("AutoIncError", TRUE))
            Check.True(CursorSetProp("Buffering", mode))
            LOCAL ARRAY values[2]
            values[1] := 100
            values[2] := 15
            _TALLY := 8
            Check.Equal(2088u, Check.ThrowsAny<Error>((Action){ =>
                APPEND FROM ARRAY values
            }):SubCode)
            Check.Equal(0, (INT)_TALLY)
            Check.Equal(0, (INT)RecCount())
            Check.True(Eof())
            APPEND BLANK
            Check.Equal(42, (INT)FieldGet(1))
            Check.Equal(IIF(mode == 5, -1, 1), FoxRecNo())
            Check.Equal(1, TableRevert())
        }, FALSE)
END CLASS
END NAMESPACE
