USING System
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests

[Trait("Suite", "EmbeddedSQL")];
CLASS BufferingAutoIncTests

    [Fact];
    METHOD AutoIncErrorDefaults() AS VOID
        RunInEmbeddedSqlScope({ =>
            VAR saved := (LOGIC)CursorGetProp("AutoIncError", 0)
            TRY
                SET AUTOINCERROR OFF
                Check.False((LOGIC)CursorGetProp("AutoIncError", 0))
                CREATE TABLE edits FREE (id I AUTOINC, qty I)
                VAR path := (STRING)DbInfo(DBI_FULLPATH)
                Check.True(CursorSetProp("AutoIncError", 1, 0))
                Check.Equal("ON", (STRING)Set("AUTOINCERROR"))
                Check.False((LOGIC)CursorGetProp("AutoIncError"))
                INSERT INTO edits VALUES (101, 2)
                Check.Equal(1, (INT)FieldGet(1))
                DbCloseArea()
                Check.True(DbUseArea(TRUE, "DBFVFP", path, "edits", TRUE, FALSE))
                SET AUTOINCERROR OFF
                Check.True(DbUseArea(TRUE, "DBFVFP", path, "other", TRUE, FALSE))
                Check.True((LOGIC)CursorGetProp("AutoIncError", "edits"))
                Check.False((LOGIC)CursorGetProp("AutoIncError"))
                Check.True(CursorSetProp("AutoIncError", 2, 0))
                Check.True((LOGIC)CursorGetProp("AutoIncError", 0))
                Check.True(CursorSetProp("AutoIncError", 2))
                Check.False((LOGIC)CursorGetProp("AutoIncError"))
                Check.True(CursorSetProp("AutoIncError", "on"))
                Check.True(CursorSetProp("AutoIncError", "off", 0))
                Check.True(CursorSetProp("AutoIncError", DBNull.Value, "edits"))
                Check.True((LOGIC)CursorGetProp("AutoIncError"))
                Check.False((LOGIC)CursorGetProp("AutoIncError", "edits"))
                Check.Equal("OFF", (STRING)Set("AUTOINCERROR"))
            FINALLY
                CursorSetProp("AutoIncError", saved, 0)
            END TRY
        }, FALSE)

    [Theory, InlineData(1), InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD AutoIncErrorAssignments(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I AUTOINC NEXTVALUE 10, qty I)
            INSERT INTO edits (qty) VALUES (1)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            Check.Equal(2088u, Check.ThrowsAny<Error>((Action){ => FieldPut(1, 99) }):SubCode)
            LOCAL ARRAY errors[1]
            Check.Equal(1, (INT)AError(errors))
            Check.Equal(2088, (INT)errors[1])
            Check.Equal("Field ID is read-only", (STRING)errors[2])
            Check.Equal("ID", (STRING)errors[3])
            Check.True(IsNull(errors[4]))
            UPDATE edits SET id = 100 WHERE qty = 2
            Check.Equal(2088u, Check.ThrowsAny<Error>((Action){ =>
                UPDATE edits SET qty = 2, id = .NULL.
            }):SubCode)
            // SQL preserves DBFVFP statement atomicity on the failing row. REPLACE keeps prior clauses.
            Check.Equal(1, (INT)FieldGet(2))
            IF mode > 1
                Check.Equal("111", (STRING)GetFldState(-1))
            ENDIF
            Check.Equal(2088u, Check.ThrowsAny<Error>((Action){ =>
                REPLACE qty WITH 3, id WITH 100
            }):SubCode)
            Check.Equal(3, (INT)FieldGet(2))
            Check.True(CursorSetProp("AutoIncError", FALSE))
            REPLACE id WITH 101, qty WITH 4
            Check.Equal(10, (INT)FieldGet(1))
            Check.Equal(4, (INT)FieldGet(2))
            IF mode > 1
                Check.Equal("122", (STRING)GetFldState(-1))
                Check.True(TableUpdate(1))
            ENDIF
            UPDATE edits SET id = "ignored", qty = 5
            IF mode > 1
                Check.Equal("122", (STRING)GetFldState(-1))
                Check.True(TableUpdate(1))
            ENDIF
            GO TOP
            Check.Equal(10, (INT)FieldGet(1))
            Check.Equal(5, (INT)FieldGet(2))
        }, FALSE)

    // VFP 9 reserves the generated key before rejecting FROM ARRAY only.
    [Theory, InlineData(1), InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD AutoIncErrorInserts(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR feed (id I, qty I)
            INSERT INTO feed VALUES (99, 5)
            CREATE CURSOR edits (id I AUTOINC NEXTVALUE 10 STEP 2, qty I)
            INSERT INTO edits (qty) VALUES (1)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            PRIVATE id := 100
            PRIVATE qty := 3
            VAR item := CreateObject("Empty")
            AddProperty(item, "id", 101)
            AddProperty(item, "qty", 4)
            LOCAL ARRAY values[2]
            values[1] := 102
            values[2] := 6
            Check.Equal(2088u, Check.ThrowsAny<Error>((Action){ =>
                INSERT INTO edits SELECT id, qty FROM feed WHERE qty = 0
            }):SubCode)
            Check.Equal(1, (INT)RecNo())
            FOR VAR kind := 2 TO 6
                LOCAL insertRow := { =>
                    DO CASE
                    CASE kind == 2
                        INSERT INTO edits VALUES (.NULL., 2)
                    CASE kind == 3
                        INSERT INTO edits FROM MEMVAR
                    CASE kind == 4
                        INSERT INTO edits FROM NAME item
                    CASE kind == 5
                        INSERT INTO edits SELECT id, qty FROM feed
                    OTHERWISE
                        INSERT INTO edits FROM ARRAY values
                    ENDCASE
                } AS Action
                Check.True(CursorSetProp("AutoIncError", TRUE))
                GO TOP
                Check.Equal(2088u, Check.ThrowsAny<Error>(insertRow):SubCode)
                Check.Equal(kind - 1, (INT)RecCount())
                Check.Equal(kind != 5, Eof())
                IF kind == 5 .OR. kind == 6
                    Check.Equal(IIF(kind == 5, 1, 0), (INT)_TALLY)
                ENDIF
                Check.True(CursorSetProp("AutoIncError", FALSE))
                insertRow()
                Check.Equal(10 + 2 * IIF(kind == 6, kind, kind - 1), (INT)FieldGet(1))
                Check.Equal(kind, (INT)FieldGet(2))
                IF mode > 1
                    Check.Equal(IIF(kind == 5 .AND. mode < 4, "111", "344"), (STRING)GetFldState(-1))
                    Check.True(TableUpdate(1))
                ENDIF
            NEXT
        }, FALSE)
END CLASS
END NAMESPACE
