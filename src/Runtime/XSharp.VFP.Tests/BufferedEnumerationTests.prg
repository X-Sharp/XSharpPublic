USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests

[Trait("Suite", "EmbeddedSQL")];
CLASS BufferedEnumerationTests
    [Theory, InlineData(4, 1, FALSE, FALSE), InlineData(4, 1, FALSE, TRUE), InlineData(4, 1, TRUE, FALSE), InlineData(4, 1, TRUE, TRUE), InlineData(4, 2, FALSE, FALSE), InlineData(4, 2, FALSE, TRUE), InlineData(4, 2, TRUE, FALSE), InlineData(4, 2, TRUE, TRUE), ;
        InlineData(5, 1, FALSE, FALSE), InlineData(5, 1, FALSE, TRUE), InlineData(5, 1, TRUE, FALSE), InlineData(5, 1, TRUE, TRUE), InlineData(5, 2, FALSE, FALSE), InlineData(5, 2, FALSE, TRUE), InlineData(5, 2, TRUE, FALSE), InlineData(5, 2, TRUE, TRUE)];
    METHOD BufferingEnumerationAfterSharedAppends(mode AS INT, count AS INT, noFire AS LOGIC, pendingPosition AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE sample FREE (id I, qty I)
            INSERT INTO sample VALUES (1, 0)
            USE
            USE sample SHARED ALIAS edits
            Check.True(CursorSetProp("Buffering", mode))
            DbAppend()
            REPLACE id WITH 77, qty WITH 7
            DbAppend()
            REPLACE id WITH 78, qty WITH 8
            GO 1
            IF pendingPosition
                DbGoTo(-2)
            ENDIF
            USE sample AGAIN IN 0 SHARED ALIAS writer
            DbSelectArea("writer")
            FOR VAR i := 1 TO count
                DbAppend()
                FieldPut(1, 90 + i)
            NEXT
            Check.True(DbUnlock())
            DbSelectArea("edits")
            // No count or navigation call may refresh the slots before enumeration.
            Check.Equal(-1, (INT)GetNextModified(1 + count, "edits", noFire))
            Check.Equal(-2, (INT)GetNextModified(-1, "edits", noFire))
            Check.Equal(0, (INT)GetNextModified(-2, "edits", noFire))
            Check.Equal(IIF(pendingPosition, -2, 1), FoxRecNo())
            REPLACE qty WITH 55
            Check.Equal(IIF(pendingPosition, 78, 1), (INT)FieldGet(1))
            Check.True(TableUpdate(1))
            DbGoTo(IIF(pendingPosition, count + 3, 1))
            Check.Equal(IIF(pendingPosition, 78, 1), (INT)FieldGet(1))
            Check.Equal(55, (INT)FieldGet(2))
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingEnumerationAfterRevert(noFire AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE sample FREE (id I)
            INSERT INTO sample VALUES (1)
            USE
            USE sample SHARED ALIAS edits
            Check.True(CursorSetProp("Buffering", 5))
            FOR VAR i := 1 TO 3
                DbAppend()
                FieldPut(1, 70 + i)
            NEXT
            GO 1
            DbGoTo(-2)
            Check.Equal(1, TableRevert())
            GO 1
            USE sample AGAIN IN 0 SHARED ALIAS writer
            DbSelectArea("writer")
            DbAppend()
            FieldPut(1, 99)
            Check.True(DbUnlock())
            DbSelectArea("edits")
            Check.Equal(-1, (INT)GetNextModified(2, "edits", noFire))
            Check.Equal(-3, (INT)GetNextModified(-1, "edits", noFire))
            Check.Equal(0, (INT)GetNextModified(-3, "edits", noFire))
            Check.Equal(1, FoxRecNo())
        }, FALSE)
END CLASS

END NAMESPACE
