USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests

[Trait("Suite", "EmbeddedSQL")];
CLASS BufferedNavigationTests

    [Theory, InlineData(4), InlineData(5)];
    METHOD BufferingScanChangedKey(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (10)
            INSERT INTO edits VALUES (20)
            INSERT INTO edits VALUES (30)
            INDEX ON id TAG idx
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            VAR expected := <INT>{1, 2, 3, 1}
            VAR count := 0
            GO TOP
            SCAN
                count++
                Check.True(count <= 4)
                Check.Equal(expected[count], FoxRecNo())
                IF FoxRecNo() == 1
                    FieldPut(1, 99)
                ENDIF
            ENDSCAN
            Check.Equal(4, count)
            Check.True(Eof())
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingSkipChangedKey(descending AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (10)
            INSERT INTO edits VALUES (20)
            INSERT INTO edits VALUES (30)
            IF descending
                INDEX ON id TAG idx FOR id > 0 DESCENDING
            ELSE
                INDEX ON id TAG idx FOR id > 0
            ENDIF
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            GO TOP
            FieldPut(1, IIF(descending, 5, 25))
            SKIP
            Check.Equal(2, FoxRecNo())
            SKIP
            Check.Equal(1, FoxRecNo())
            Check.Equal(1, TableRevert(TRUE))
            GO BOTTOM
            FieldPut(1, IIF(descending, 25, 5))
            SKIP -1
            Check.Equal(2, FoxRecNo())
            Check.False(Bof())
            Check.Equal(1, TableRevert(TRUE))
            SET DELETED OFF
            GO TOP
            FieldPut(1, IIF(descending, 15, 25))
            SKIP 2
            Check.Equal(IIF(descending, 1, 3), FoxRecNo())
            Check.Equal(1, TableRevert(TRUE))
            SET DELETED ON
            GO TOP
            FieldPut(1, IIF(descending, 15, 25))
            SKIP 2
            Check.Equal(IIF(descending, 3, 1), FoxRecNo())
        }, FALSE)

    [Theory, InlineData(21, 1), InlineData(35, 3)];
    METHOD BufferingSkipMergedKeys(replacement AS INT, expected AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (10)
            INSERT INTO edits VALUES (20)
            INSERT INTO edits VALUES (30)
            INSERT INTO edits VALUES (40)
            INDEX ON id TAG idx
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            OrdScope(1, 35)
            GO TOP
            FieldPut(1, 25)
            SKIP
            Check.Equal(2, FoxRecNo())
            FieldPut(1, replacement)
            SKIP
            Check.Equal(expected, FoxRecNo())
            GO BOTTOM
            Check.Equal(IIF(replacement == 21, 3, 2), FoxRecNo())
            SKIP
            Check.True(Eof())
        }, FALSE)

    [Fact];
    METHOD BufferingSeekChangedKey() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (10)
            INSERT INTO edits VALUES (20)
            INSERT INTO edits VALUES (30)
            INDEX ON id TAG idx
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            GO BOTTOM
            GO 1
            FieldPut(1, 25)
            SKIP
            Check.Equal(3, FoxRecNo())
            Check.Equal(1, TableRevert(TRUE))
            Check.True(DbSeek(10))
            FieldPut(1, 30)
            SKIP
            Check.Equal(2, FoxRecNo())
            Check.True(Found())
            SKIP
            Check.Equal(1, FoxRecNo())
            SKIP
            Check.Equal(3, FoxRecNo())
        }, FALSE)

    [Theory, InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD BufferingIndexProbe(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (10)
            INSERT INTO edits VALUES (20)
            INSERT INTO edits VALUES (30)
            INDEX ON id TAG idx
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            GO TOP
            SKIP -1
            Check.True(Bof())
            Check.False(IndexSeek(99, FALSE, "edits", "idx"))
            Check.False(Bof())
            Check.True(IndexSeek(30, FALSE, "edits", "idx"))
            SKIP
            Check.Equal(2, FoxRecNo())
            Check.True(Found())
            GO BOTTOM
            SKIP
            Check.True(IndexSeek(10, FALSE, "edits", "idx"))
            Check.True(Eof())
            Check.False(Found())
            GO TOP
            FieldPut(1, 25)
            Check.False(IndexSeek(25, FALSE, "edits", "idx"))
            Check.True(IndexSeek(10, FALSE, "edits", "idx"))
            Check.Equal(1, FoxRecNo())
            Check.Equal(25, (INT)FieldGet(1))
            Check.True(IndexSeek(25, TRUE, "edits", "idx"))
            Check.Equal(1, FoxRecNo())
            FieldPut(1, 26)
            Check.True(IndexSeek(30, FALSE, "edits", "idx"))
            SKIP
            Check.Equal(3, FoxRecNo())
            Check.True(Found())
        }, FALSE)

    [Theory, InlineData(10, "idx", 2), InlineData(30, "idx", 3), InlineData(30, "other", 2)];
    METHOD BufferingIndexProbePosition(key AS INT, tag AS STRING, expected AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (10, 10)
            INSERT INTO edits VALUES (20, 20)
            INSERT INTO edits VALUES (30, 30)
            INDEX ON qty TAG other
            INDEX ON id TAG idx
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            GO TOP
            IF key == 10
                Check.True(IndexSeek(key, FALSE, "edits", tag))
            ENDIF
            FieldPut(1, 25)
            Check.True(IndexSeek(key, FALSE, "edits", tag))
            SKIP
            Check.Equal(expected, FoxRecNo())
        }, FALSE)

    [Fact];
    METHOD BufferingIndexProbeValidatedKeys() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (10)
            INSERT INTO edits VALUES (20)
            INSERT INTO edits VALUES (30)
            INDEX ON id TAG idx
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            GO TOP
            FieldPut(1, 35)
            GO 2
            Check.True(IndexSeek(35, TRUE, "edits", "idx"))
            FieldPut(1, 25)
            Check.True(IndexSeek(35, FALSE, "edits", "idx"))
            Check.False(IndexSeek(10, FALSE, "edits", "idx"))
            Check.False(IndexSeek(25, FALSE, "edits", "idx"))
            Check.Equal(1, (INT)GetNextModified(0))
            Check.True(IndexSeek(25, FALSE, "edits", "idx"))
            SKIP
            Check.Equal(3, FoxRecNo())
            DbAppend()
            FieldPut(1, 50)
            Check.False(IndexSeek(50, FALSE, "edits", "idx"))
            Check.False(IndexSeek(0, FALSE, "edits", "idx"))
            Check.Equal(-1, FoxRecNo())
            GO TOP
            Check.True(IndexSeek(50, TRUE, "edits", "idx"))
            FieldPut(1, 60)
            Check.True(IndexSeek(50, FALSE, "edits", "idx"))
            Check.False(IndexSeek(60, FALSE, "edits", "idx"))
            Check.Equal(-1, FoxRecNo())
        }, FALSE)
END CLASS
END NAMESPACE
