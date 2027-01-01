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

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingChangeScopeDuringScan(descending AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (10)
            INSERT INTO edits VALUES (20)
            INSERT INTO edits VALUES (30)
            INSERT INTO edits VALUES (40)
            IF descending
                INDEX ON id TAG idx DESCENDING
            ELSE
                INDEX ON id TAG idx
            ENDIF
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            GO 1
            FieldPut(1, 25)
            GO TOP
            Check.Equal(IIF(descending, 4, 2), FoxRecNo())
            OrdScope(0, IIF(descending, 33, 21))
            OrdScope(1, IIF(descending, 21, 33))
            SKIP
            Check.Equal(IIF(descending, 3, 1), FoxRecNo())
            GO TOP
            Check.Equal(IIF(descending, 3, 1), FoxRecNo())
            SKIP
            Check.Equal(IIF(descending, 1, 3), FoxRecNo())
            OrdScope(0, IIF(descending, 40, 10))
            OrdScope(1, IIF(descending, 10, 40))
            SKIP
            Check.Equal(IIF(descending, 2, 4), FoxRecNo())
            Check.Equal(1, TableRevert(TRUE))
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
            Check.False(IndexSeek(25, TRUE, "edits", "idx"))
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

    [Theory, InlineData(TRUE), InlineData(FALSE)];
    METHOD BufferingDirectGoRetainsOrderedKey(editFirst AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (10)
            INSERT INTO edits VALUES (20)
            INSERT INTO edits VALUES (30)
            INSERT INTO edits VALUES (40)
            INDEX ON id TAG idx
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            GO TOP
            SKIP
            IF editFirst
                FieldPut(1, 35)
            ENDIF
            GO 1
            GO 2
            IF !editFirst
                FieldPut(1, 35)
            ENDIF
            SKIP
            Check.Equal(3, FoxRecNo())
            Check.True(DbSeek(35))
            SKIP
            Check.Equal(4, FoxRecNo())
        }, FALSE)

    [Theory, InlineData(3), InlineData(5)];
    METHOD BufferingFoundAtBoundaries(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (10)
            INDEX ON id TAG idx FOR id > 0
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            Check.True(DbSeek(10))
            SKIP
            Check.True(Eof())
            Check.False(Found())
            SKIP -1
            Check.True(Found())
            SKIP -1
            Check.True(Bof())
            Check.False(Found())
            GO TOP
            Check.True(Found())
            FieldPut(1, 11)
            Check.True(TableUpdate(TRUE))
            Check.True(Found())
            DbAppend()
            Check.True(Found())
            Check.Equal(1, TableRevert())
            Check.False(Found())
            GO TOP
            Check.True(Found())
            FieldPut(1, 0)
            GO TOP
            Check.True(Bof())
            Check.True(Eof())
            Check.False(DbSeek(11))
            Check.False(Bof())
            Check.True(Eof())
            GO BOTTOM
            Check.True(Bof())
            Check.True(Eof())
        }, FALSE)

    [Theory, InlineData(3), InlineData(5)];
    METHOD BufferingKeyMatchCurrentImage(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (10, 1)
            INSERT INTO edits VALUES (20, 2)
            INDEX ON qty TAG other
            INDEX ON id TAG idx
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            Check.True(DbSeek(10))
            FieldPut(1, 25)
            Check.False(KeyMatch(10, 2, "edits"))
            Check.True(Found())
            Check.Equal(IIF(mode == 3, 1, 2), (INT)GetFldState(1))
            Check.True(KeyMatch(2, 1, "edits"))
            Check.True(KeyMatch(25, 2, "edits"))
            Check.Equal(1, FoxRecNo())
            Check.Equal("IDX", Upper(OrdName()))
            Check.False(DbSeek(99))
            Check.True(KeyMatch(25))
            Check.True(Eof())
            Check.False(Found())
            DbAppend()
            FieldPut(1, 55)
            Check.True(KeyMatch(55))
            Check.Equal(IIF(mode == 3, 3, -1), FoxRecNo())
            Check.Equal(IIF(mode == 3, 1, 4), (INT)GetFldState(1))
            Check.False(Found())
        }, FALSE)

    [Theory, InlineData(1, TRUE), InlineData(1, FALSE), InlineData(5, TRUE), InlineData(5, FALSE)];
    METHOD BufferingCharacterSeek(mode AS INT, exact AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (code C(8), nick C(8) NULL)
            INSERT INTO edits VALUES ("abc", "abc")
            INSERT INTO edits VALUES ("abcde", "abcde")
            INDEX ON nick TAG nickidx
            INDEX ON code TAG idx
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            IF exact
                SET EXACT ON
            ELSE
                SET EXACT OFF
            ENDIF
            Check.Equal(!exact, DbSeek("ab"))
            Check.False(Seek("abca", "edits", "nickidx"))
            Check.True(DbSeek("abc  "))
            FieldPut(1, "abba")
            Check.Equal(!exact, DbSeek("ab"))
            Check.Equal(!exact, IndexSeek("abc", FALSE))
            Check.False(DbSeek("abcde   z"))
            Check.True(Eof())
            Check.False(IndexSeek("abcde    ", FALSE))
            Check.True(DbSeek("abcde"))
            Check.Equal(2, FoxRecNo())
            Check.False(Seek("abca", "edits", "nickidx"))
            Check.Equal(!exact, Seek("ab", "edits", "nickidx"))
            Check.True(Seek("abcde", "edits", "nickidx"))
        }, FALSE)

    [Fact];
    METHOD BufferingUniqueDoesNotPromoteSuppressedRows() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (10, 1)
            INSERT INTO edits VALUES (10, 2)
            INSERT INTO edits VALUES (30, 3)
            INDEX ON id TAG idx UNIQUE
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            GO TOP
            FieldPut(1, 20)
            GO TOP
            Check.Equal(1, FoxRecNo())
            SKIP
            Check.Equal(3, FoxRecNo())
            Check.False(DbSeek(10))
            Check.True(TableUpdate(TRUE))
            Check.False(DbSeek(10))
            GO 2
            FieldPut(2, 8)
            Check.False(DbSeek(10))
            GO 1
            FieldPut(1, 30)
            Check.True(DbSeek(30))
            Check.Equal(3, FoxRecNo())
            Check.True(TableUpdate(TRUE))
            Check.True(DbSeek(30))
            Check.Equal(3, FoxRecNo())
        }, FALSE)

    [Fact];
    METHOD BufferingConditionalUniqueOwner() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (10, 1)
            INSERT INTO edits VALUES (20, 2)
            INDEX ON id TAG idx FOR qty > 0 UNIQUE
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            GO TOP
            FieldPut(2, 0)
            Check.False(DbSeek(10))
            GO 2
            FieldPut(1, 10)
            GO 1
            FieldPut(2, 1)
            Check.True(DbSeek(10))
            Check.Equal(2, FoxRecNo())
            Check.Equal(1, TableRevert())
            Check.False(DbSeek(10))
            DbAppend()
            FieldPut(1, 50)
            FieldPut(2, 5)
            Check.False(IndexSeek(50, FALSE))
            Check.True(DbSeek(50))
            Check.Equal(-1, FoxRecNo())
            FieldPut(1, 55)
            Check.True(IndexSeek(50, FALSE))
            Check.False(IndexSeek(55, FALSE))
            Check.True(DbSeek(55))
            Check.Equal(-1, FoxRecNo())
        }, FALSE)

    [Theory, InlineData(4, 1, FALSE), InlineData(4, 2, FALSE), InlineData(4, 1, TRUE), InlineData(4, 2, TRUE)];
    [InlineData(5, 1, FALSE), InlineData(5, 2, FALSE), InlineData(5, 1, TRUE), InlineData(5, 2, TRUE)];
    METHOD BufferingUniquePartialUpdate(mode AS INT, pending AS INT, descending AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            IF mode == 4
                CREATE CURSOR edits (id I)
            ELSE
                CREATE TABLE edits FREE (id I)
            ENDIF
            INSERT INTO edits VALUES (10)
            INSERT INTO edits VALUES (20)
            INSERT INTO edits VALUES (30)
            IF descending
                INDEX ON id TAG idx DESCENDING UNIQUE
            ELSE
                INDEX ON id TAG idx UNIQUE
            ENDIF
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            VAR submitted := 3 - pending
            DbGoTo(pending)
            FieldPut(1, 50)
            DbGoTo(submitted)
            FieldPut(1, 50)
            Check.True(DbSeek(50))
            Check.Equal(pending, FoxRecNo())

            // Publishing the suppressed duplicate gives it the physical key.
            DbGoTo(submitted)
            Check.True(TableUpdate(0))
            Check.Equal(pending, (INT)GetNextModified(0))
            Check.True(DbSeek(50))
            Check.Equal(IIF(descending, 2, 1), FoxRecNo())
            SKIP
            Check.Equal(IIF(descending, 1, 2), FoxRecNo())
            SKIP
            Check.Equal(!descending, Eof())
            IF descending
                Check.Equal(3, FoxRecNo())
            ENDIF

            DbGoTo(pending)
            Check.Equal(1, TableRevert())
            Check.True(DbSeek(50))
            Check.Equal(submitted, FoxRecNo())
            Check.True(DbSeek(pending * 10))
            Check.Equal(pending, FoxRecNo())
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingUniqueRespectsEditOrder(transactional AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (10)
            INSERT INTO edits VALUES (20)
            INSERT INTO edits VALUES (30)
            INDEX ON id TAG idx UNIQUE
            SET MULTILOCKS ON
            IF transactional
                Check.True(MakeTransactable())
            ENDIF
            Check.True(CursorSetProp("Buffering", 5))
            GO 3
            FieldPut(1, 50)
            GO 1
            FieldPut(1, 50)
            Check.True(DbSeek(50))
            Check.Equal(3, FoxRecNo())
            IF transactional
                BEGIN TRANSACTION
                    Check.True(TableUpdate(TRUE))
                    Check.True(DbSeek(50))
                    Check.Equal(1, FoxRecNo())
                ROLLBACK
                Check.True(DbSeek(50))
                Check.Equal(3, FoxRecNo())
                BEGIN TRANSACTION
            ENDIF
            Check.True(TableUpdate(TRUE))
            IF transactional
                END TRANSACTION
            ENDIF
            Check.True(DbSeek(50))
            Check.Equal(1, FoxRecNo())
            GO 2
            FieldPut(1, 50)
            GO 1
            FieldPut(1, 60)
            Check.False(DbSeek(50))
            Check.True(TableUpdate(TRUE))
            Check.True(DbSeek(50))
            Check.Equal(2, FoxRecNo())
        }, FALSE)
END CLASS
END NAMESPACE
