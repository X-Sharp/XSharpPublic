USING System
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests

[Trait("Suite", "EmbeddedSQL")];
CLASS BufferedSeekTests

    PRIVATE STATIC METHOD OpenEdits(mode AS INT) AS VOID
        CREATE CURSOR edits (id I)
        INSERT INTO edits VALUES (10)
        INSERT INTO edits VALUES (20)
        INSERT INTO edits VALUES (30)
        INDEX ON id TAG idx
        INDEX ON id TAG active FOR !DELETED()
        SET MULTILOCKS ON
        Check.True(CursorSetProp("Buffering", mode))
        GO TOP

    [Theory, InlineData(1), InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD IndexSeekMovesOnlyOnHit(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenEdits(mode)
            Check.True(IndexSeek(20, TRUE, "edits", "idx"))
            Check.True(Found())
            Check.Equal(2, FoxRecNo())
            Check.False(IndexSeek(99, TRUE, "edits", 1))
            Check.False(Found())
            Check.False(Eof())
            Check.Equal(2, FoxRecNo())
            Check.Equal("ACTIVE", Upper(OrdName()))
            Check.False(Seek(99))
            Check.True(Eof())
            Check.False(IndexSeek(99, TRUE))
            Check.True(Eof())
        }, FALSE)

    [Theory, InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD IndexSeekMovesToLastValidatedKey(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenEdits(mode)
            FieldPut(1, 25)
            Check.False(IndexSeek(25, TRUE, "edits", "idx"))
            Check.Equal(1, FoxRecNo())
            Check.Equal(2, (INT)GetFldState(1))
            IF mode >= 4
                Check.Equal(0, (INT)GetNextModified(0, "edits", TRUE))
            ENDIF
            Check.True(IndexSeek(10, TRUE, "edits", "idx"))
            Check.True(Found())
            Check.Equal(1, FoxRecNo())
            Check.Equal(25, (INT)FieldGet(1))
            Check.Equal(IIF(mode < 4, 1, 2), (INT)GetFldState(1))
            Check.Equal(IIF(mode < 4, 0, 1), TableRevert(TRUE))
            GO 1
            Check.Equal(IIF(mode < 4, 25, 10), (INT)FieldGet(1))
        }, FALSE)

    [Theory, InlineData(3), InlineData(5)];
    METHOD IndexProbeValidationErrors(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (10)
            INSERT INTO edits VALUES (20)
            INDEX ON id TAG idx CANDIDATE
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            GO TOP
            FieldPut(1, 20)
            Check.False(IndexSeek(99, TRUE))
            Check.True(IndexSeek(20, FALSE))
            Check.Equal(1884u, Check.ThrowsAny<Error>((Action){ => IndexSeek(10, TRUE) }):SubCode)
            Check.Equal(1884u, Check.ThrowsAny<Error>((Action){ => IndexSeek(20, TRUE) }):SubCode)
            Check.Equal(1884u, Check.ThrowsAny<Error>((Action){ => KeyMatch(99) }):SubCode)
            Check.Equal(1884u, Check.ThrowsAny<Error>((Action){ => KeyMatch(20) }):SubCode)
            Check.Equal(1, FoxRecNo())
            Check.Equal(1, TableRevert(TRUE))
            Check.Equal(10, (INT)FieldGet(1))
        }, FALSE)

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD KeyMatchIgnoresFiltersButRespectsTagCondition(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenEdits(mode)
            SET DELETED ON
            GO 2
            DELETE
            GO 1
            DbSetFilter({ => (INT)FieldGet(1) < 30 }, "id < 30")
            Check.False(IndexSeek(20, TRUE, "edits", 1))
            Check.True(KeyMatch(20, 1, "edits"))
            Check.False(KeyMatch(20, 2, "edits"))
            Check.True(KeyMatch(30))
            Check.False(Found())
            Check.False(IndexSeek(30, TRUE))
            Check.Equal(1, FoxRecNo())
            Check.Equal("ACTIVE", Upper(OrdName()))
        }, FALSE)

    [Theory, InlineData(3), InlineData(5)];
    METHOD InvalidSeekArgumentsPreservePendingEdit(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenEdits(mode)
            FieldPut(1, 25)
            Check.Equal(11u, Check.ThrowsAny<Error>((Action){ => IndexSeek(20, 2) }):SubCode)
            Check.Equal(13u, Check.ThrowsAny<Error>((Action){ => Seek(20, "missing") }):SubCode)
            Check.Equal(17u, Check.ThrowsAny<Error>((Action){ => KeyMatch(20, 1, 0) }):SubCode)
            Check.Equal(26u, Check.ThrowsAny<Error>((Action){ => IndexSeek(20, TRUE, 32767) }):SubCode)
            Check.Equal(11u, Check.ThrowsAny<Error>((Action){ => KeyMatch(20, "idx") }):SubCode)
            Check.Equal(11u, Check.ThrowsAny<Error>((Action){ => KeyMatch(20, 0) }):SubCode)
            Check.Equal(26u, Check.ThrowsAny<Error>((Action){ => KeyMatch(20, 3) }):SubCode)
            Check.Equal(1683u, Check.ThrowsAny<Error>((Action){ => Seek(20, "edits", "missing") }):SubCode)
            Check.Equal(1683u, Check.ThrowsAny<Error>((Action){ => IndexSeek(20, TRUE, "edits", 3) }):SubCode)
            Check.Equal(1683u, Check.ThrowsAny<Error>((Action){ => IndexSeek(20, FALSE, "edits", "") }):SubCode)
            Check.Equal("ACTIVE", Upper(OrdName()))
            OrdSetFocus(0)
            Check.Equal(26u, Check.ThrowsAny<Error>((Action){ => KeyMatch(20) }):SubCode)
            Check.Equal(26u, Check.ThrowsAny<Error>((Action){ => IndexSeek(20, TRUE) }):SubCode)
            Check.Equal(26u, Check.ThrowsAny<Error>((Action){ => Seek(20) }):SubCode)
            Check.True(IndexSeek(20, FALSE, "edits", 0))
            Check.Equal("", OrdName())
            Check.Equal(1, FoxRecNo())
            Check.Equal(2, (INT)GetFldState(1))
            Check.Equal(1, TableRevert(TRUE))
            Check.Equal(10, (INT)FieldGet(1))
        }, FALSE)

END CLASS
END NAMESPACE
