USING System
USING XSharp.TestSupport
USING XSharp.RDD
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests

[Trait("Suite", "EmbeddedSQL")];
CLASS BufferingTests

    [Fact];
    METHOD BufferingImages() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I, note M)
            INSERT INTO edits VALUES (1, 11, "before")
            INSERT INTO edits VALUES (2, 22, "other")
            GO TOP
            SET MULTILOCKS OFF
            Check.Equal(1589u, Check.Throws<Error>((Action){ => CursorSetProp("Buffering", 5) }):SubCode)
            Check.Equal(1586u, Check.Throws<Error>((Action){ => OldVal("qty") }):SubCode)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            FieldPut(2, 33)
            FieldPut(3, "new")
            Check.Equal(11, (INT)OldVal("qty"))
            Check.Equal("before", (STRING)CurVal("note"))
            Check.Equal("new", (STRING)FieldGet(3))
            Check.Equal("1122", (STRING)GetFldState(-1))
            GO 2
            Check.Equal("1111", (STRING)GetFldState(-1))
            DbDelete()
            Check.True(Deleted())
            Check.Equal(1, (INT)GetNextModified(0))
            Check.Equal(2, (INT)GetNextModified(1))
            Check.Equal(1, TableRevert())
            Check.False(Deleted())
            GO TOP
            Check.Equal(33, (INT)FieldGet(2))
            Check.True(TableUpdate(1))
            Check.Equal(0, (INT)GetNextModified(0))
            Check.Equal(33, (INT)CurVal("qty"))
            Check.Equal("new", (STRING)OldVal("note"))
        }, FALSE)

    [Fact];
    METHOD BufferingConflict() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE TABLE edits FREE (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            DbCloseArea()
            DbUseArea(TRUE, "DBFVFP", path, "edits", TRUE, FALSE)
            DbUseArea(TRUE, "DBFVFP", path, "other", TRUE, FALSE)
            SET MULTILOCKS ON
            DbSelectArea("edits")
            Check.True(CursorSetProp("Buffering", 5))
            FieldPut(2, 33)
            DbSelectArea("other")
            Check.Equal(11, (INT)FieldGet(2))
            Check.True(RLock())
            FieldPut(1, 4)
            DbUnlock()
            DbSelectArea("edits")
            Check.Equal(4, (INT)CurVal("id"))
            Check.Equal(1, (INT)OldVal("id"))
            Check.False(TableUpdate())
            Check.Equal(1585u, ((Error)RuntimeState.LastRddError):SubCode)
            Check.Equal(33, (INT)FieldGet(2))
            Check.True(TableUpdate(0, TRUE))
            DbSelectArea("other")
            GO TOP
            Check.Equal(1, (INT)FieldGet(1))
            Check.Equal(33, (INT)FieldGet(2))
        }, FALSE)
END CLASS
END NAMESPACE
