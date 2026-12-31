USING System
USING XSharp.TestSupport
USING XSharp.RDD
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests

[Trait("Suite", "EmbeddedSQL")];
CLASS BufferedAliasTests

    [Fact];
    METHOD BufferingSessionDefaults() AS VOID
        RunInEmbeddedSqlScope({ =>
            VAR previous := (INT)CursorGetProp("Buffering", 0)
            TRY
                SET MULTILOCKS ON
                Check.True(CursorSetProp("Buffering", 5, 0))
                CREATE TABLE edits FREE (id I, qty I)
                Check.Equal(1, (INT)CursorGetProp("Buffering"))
                INSERT INTO edits VALUES (1, 11)
                VAR path := (STRING)DbInfo(DBI_FULLPATH)
                CREATE CURSOR scratch (id I)
                Check.Equal(1, (INT)CursorGetProp("Buffering"))
                SELECT id FROM edits INTO CURSOR writable READWRITE
                Check.Equal(1, (INT)CursorGetProp("Buffering"))
                SELECT id FROM edits INTO TABLE tabout
                Check.Equal(1, (INT)CursorGetProp("Buffering"))
                DbSelectArea("edits")
                DbCloseArea()
                DbUseArea(TRUE, "DBFVFP", path, "edits", FALSE, FALSE)
                Check.Equal(5, (INT)CursorGetProp("Buffering"))
                Check.Equal(11, (INT)FieldGet(2))
                DbCloseArea()
                DbUseArea(TRUE, "DBFVFP", path, "edits", TRUE, FALSE)
                Check.Equal(5, (INT)CursorGetProp("Buffering"))
                DbUseArea(TRUE, "DBFVFP", path, "other", TRUE, TRUE)
                Check.Equal(5, (INT)CursorGetProp("Buffering"))
                Check.True(IsReadOnly())
                Check.ThrowsAny<Error>((Action){ => FieldPut(2, 22) })
                Check.Equal(11, (INT)FieldGet(2))
                Check.Equal("111", (STRING)GetFldState(-1))
            FINALLY
                CursorSetProp("Buffering", previous, 0)
            END TRY
        }, FALSE)

    [Fact];
    METHOD BufferingDefaultRequiresMultilocksOnUse() AS VOID
        RunInEmbeddedSqlScope({ =>
            VAR previous := (INT)CursorGetProp("Buffering", 0)
            TRY
                SET MULTILOCKS OFF
                Check.True(CursorSetProp("Buffering", 3, 0))
                CREATE TABLE edits FREE (id I)
                VAR path := (STRING)DbInfo(DBI_FULLPATH)
                DbCloseArea()
                INSERT INTO edits VALUES (1)
                Check.Equal(1, (INT)CursorGetProp("Buffering", "edits"))
                DbSelectArea("edits")
                DbCloseArea()
                Check.Equal(1589u, Check.ThrowsAny<Error>((Action){ => DbUseArea(TRUE, "DBFVFP", path, "edits", TRUE, FALSE) }):SubCode)
                Check.False(Used("edits"))
                SET MULTILOCKS ON
                DbUseArea(TRUE, "DBFVFP", path, "edits", TRUE, FALSE)
                Check.Equal(3, (INT)CursorGetProp("Buffering"))
            FINALLY
                CursorSetProp("Buffering", previous, 0)
            END TRY
        }, FALSE)

    PRIVATE STATIC METHOD OpenPair(mode AS INT, writerFirst := FALSE AS LOGIC, uniqueKey := FALSE AS LOGIC, transactable := FALSE AS LOGIC) AS VOID
        IF uniqueKey
            CREATE TABLE edits FREE (id I UNIQUE)
        ELSE
            CREATE TABLE edits FREE (id I)
        ENDIF
        INSERT INTO edits VALUES (1)
        VAR path := (STRING)DbInfo(DBI_FULLPATH)
        DbCloseArea()
        SET MULTILOCKS ON
        DbSelectArea(5)
        DbUseArea(FALSE, "DBFVFP", path, IIF(writerFirst, "writer", "edits"), TRUE, FALSE)
        DbSelectArea(2)
        DbUseArea(FALSE, "DBFVFP", path, IIF(writerFirst, "edits", "writer"), TRUE, FALSE)
        DbSelectArea("edits")
        IF transactable
            Check.True(MakeTransactable())
        ENDIF
        Check.True(CursorSetProp("Buffering", mode))

    [Theory, InlineData(2, TRUE), InlineData(2, FALSE), InlineData(4, TRUE), InlineData(4, FALSE)];
    METHOD BufferingExplicitRecordLock(mode AS INT, revert AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(mode)
            FieldPut(1, 44)
            Check.True(IsRLocked())
            Check.True(IIF(revert, RLock(), RLock("1", "edits")))
            IF revert
                Check.Equal(1, TableRevert())
            ELSE
                Check.True(TableUpdate())
            ENDIF
            Check.True(IsRLocked())
            DbUnlock()
            Check.False(IsRLocked())
        }, FALSE)

    [Theory, InlineData(2, FALSE), InlineData(2, TRUE), InlineData(3, TRUE), InlineData(4, FALSE), InlineData(4, TRUE), InlineData(5, FALSE)];
    METHOD BufferingSiblingLock(mode AS INT, fileLock AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(mode)
            DbSelectArea("writer")
            Check.True(IIF(fileLock, FLock(), RLock()))
            DbSelectArea("edits")
            Check.Equal(fileLock, IsFLocked())
            Check.Equal(!fileLock, IsRLocked())
            FieldPut(1, 44)
            Check.Equal(IIF(mode == 2 .AND. fileLock, "11", "12"), (STRING)GetFldState(-1))
            Check.True(TableUpdate())
            DbSelectArea("writer")
            Check.True(IIF(fileLock, IsFLocked(), IsRLocked()))
            DbUnlock()
            DbSelectArea("edits")
            Check.False(IsFLocked())
            Check.False(IsRLocked())
            Check.Equal(44, (INT)CurVal("id"))
        }, FALSE)

    [Theory, InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD BufferingSiblingUnlock(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(mode)
            DbSelectArea("writer")
            Check.True(RLock())
            DbSelectArea("edits")
            FieldPut(1, 44)
            DbSelectArea("writer")
            DbUnlock()
            Check.Equal("WRITER", Alias())
            DbSelectArea("edits")
            Check.False(IsRLocked())
            Check.Equal(IIF(mode < 4, "11", "12"), (STRING)GetFldState(-1))
            IF mode == 4
                Check.False(TableUpdate())
                Check.Equal(1502u, ((Error)RuntimeState.LastRddError):SubCode)
                Check.True(RLock())
            ENDIF
            Check.True(TableUpdate())
            Check.Equal(44, (INT)CurVal("id"))
        }, FALSE)

    [Theory, InlineData(TRUE, TRUE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE), InlineData(FALSE, FALSE)];
    METHOD BufferingSiblingTransaction(fileLock AS LOGIC, publish AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(4, FALSE, FALSE, TRUE)
            DbSelectArea("writer")
            Check.True(IIF(fileLock, FLock(), RLock()))
            DbSelectArea("edits")
            BEGIN TRANSACTION
                FieldPut(1, 44)
                Check.True(TableUpdate())
            IF publish
                END TRANSACTION
            ELSE
                ROLLBACK
            ENDIF
            Check.Equal(IIF(publish, 44, 1), (INT)FieldGet(1))
            DbSelectArea("writer")
            Check.True(IIF(fileLock, IsFLocked(), IsRLocked()))
            DbUnlock()
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingExternalLock(fileLock AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(5)
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            VAR session := RuntimeState.DataSession
            VAR observer := DataSession{"external lock"}
            VAR tries := RuntimeState.LockTries
            TRY
                RuntimeState.SetDataSession(observer)
                DbUseArea(TRUE, "DBFVFP", path, "observer", TRUE, FALSE)
                Check.True(IIF(fileLock, FLock(), RLock()))
                RuntimeState.SetDataSession(session)
                RuntimeState.LockTries := 1
                Check.False(IsFLocked())
                Check.False(IsRLocked())
                FieldPut(1, 44)
                Check.False(TableUpdate())
                Check.Equal(130u, ((Error)RuntimeState.LastRddError):SubCode)
                Check.Equal(1, (INT)CurVal("id"))
            FINALLY
                RuntimeState.SetDataSession(observer)
                observer:CloseAll()
                RuntimeState.SetDataSession(session)
                RuntimeState.LockTries := tries
            END TRY
            Check.True(TableUpdate())
            Check.Equal(44, (INT)CurVal("id"))
        }, FALSE)

    [Theory, InlineData(2, FALSE), InlineData(5, TRUE)];
    METHOD BufferingSiblingFileLockedAppend(mode AS INT, transactional AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(mode, FALSE, FALSE, transactional)
            DbSelectArea("writer")
            Check.True(FLock())
            DbSelectArea("edits")
            IF transactional
                BEGIN TRANSACTION
            ENDIF
            DbAppend()
            FieldPut(1, 44)
            Check.Equal("34", (STRING)GetFldState(-1))
            Check.True(TableUpdate())
            IF transactional
                END TRANSACTION
            ENDIF
            Check.True(IsFLocked())
            Check.False(IsRLocked())
            Check.Equal(2, FoxRecNo())
            Check.Equal(44, (INT)FieldGet(1))
            DbSelectArea("writer")
            DbUnlock()
        }, FALSE)

    [Fact];
    METHOD BufferingFileLockedRow() AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(2)
            Check.True(FLock())
            REPLACE id WITH 44
            Check.Equal(0, TableRevert())
            Check.Equal(44, (INT)CurVal("id"))
            DbDelete()
            Check.Equal(0, TableRevert())
            Check.True(Deleted())
            DbAppend()
            FieldPut(1, 77)
            Check.Equal(1, TableRevert())
            Check.True(IsFLocked())
            DbUnlock()
        }, FALSE)

    [Fact];
    METHOD BufferingSiblingAppendRollback() AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(3, FALSE, FALSE, TRUE)
            DbAppend()
            FieldPut(1, 77)
            DbSelectArea("writer")
            Check.True(CursorSetProp("Buffering", 5))
            BEGIN TRANSACTION
                DbAppend()
                FieldPut(1, 88)
                Check.True(TableUpdate())
                DbSelectArea("edits")
                Check.Equal(3, FoxRecNo())
            ROLLBACK
            DbSelectArea("edits")
            Check.Equal(2, FoxRecNo())
            Check.Equal("34", (STRING)GetFldState(-1))
            Check.True(TableUpdate())
            Check.Equal(2, FoxRecNo())
            Check.Equal(77, (INT)FieldGet(1))
        }, FALSE)

    [Theory, InlineData(2, TRUE), InlineData(2, FALSE), InlineData(3, TRUE), InlineData(3, FALSE)];
    METHOD BufferingSiblingSubmission(mode AS INT, writerFirst AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(mode, writerFirst)
            DbAppend()
            FieldPut(1, 77)
            DbSelectArea("writer")
            Check.True(CursorSetProp("Buffering", IIF(mode == 2, 3, 5)))
            DbAppend()
            FieldPut(1, 88)
            Check.True(TableUpdate())
            Check.Equal(2, FoxRecNo())
            DbSelectArea("edits")
            Check.Equal(3, FoxRecNo())
            Check.Equal("34", (STRING)GetFldState(-1))
            DbGoTo(FoxRecNo())
            Check.Equal(77, (INT)FieldGet(1))
            Check.Equal(0, TableRevert())
            GO 2
            Check.Equal(88, (INT)FieldGet(1))
        }, FALSE)

    [Theory, InlineData(2, TRUE), InlineData(2, FALSE), InlineData(3, TRUE), InlineData(3, FALSE)];
    METHOD BufferingSharedRowAppend(mode AS INT, writerFirst AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(mode, writerFirst)
            DbAppend()
            FieldPut(1, 77)
            DbSelectArea("writer")
            IF mode == 2
                DbAppend()
                FieldPut(1, 88)
                DbUnlock()
            ELSE
                INSERT INTO writer VALUES (88)
            ENDIF
            Check.Equal("WRITER", Alias())
            Check.Equal(IIF(writerFirst, 3, 2), FoxRecNo())
            Check.Equal(3, (INT)RecCount())
            DbSelectArea("edits")
            Check.Equal(IIF(writerFirst, 2, 3), FoxRecNo())
            Check.Equal("11", (STRING)GetFldState(-1))
            Check.Equal(0, TableRevert(TRUE))
            Check.Equal(77, (INT)FieldGet(1))
            GO 2
            Check.Equal(IIF(writerFirst, 77, 88), (INT)FieldGet(1))
            GO 3
            Check.Equal(IIF(writerFirst, 88, 77), (INT)FieldGet(1))
        }, FALSE)

    [Theory, InlineData(TRUE, TRUE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE), InlineData(FALSE, FALSE)];
    METHOD BufferingSharedAppendConflict(writerFirst AS LOGIC, blank AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(3, writerFirst, TRUE)
            VAR expected := IIF(blank, 0, 88)
            TRY
                DbAppend()
                FieldPut(1, 1)
                DbSelectArea("writer")
                IF blank
                    Check.False(DbAppend())
                    Check.Equal(1884u, ((Error)RuntimeState.LastRddError):SubCode)
                ELSE
                    Check.Equal(1884u, Check.ThrowsAny<Error>((Action){ =>
                        INSERT INTO writer VALUES (88)
                    }):SubCode)
                ENDIF
                Check.Equal("WRITER", Alias())
                Check.Equal(2, FoxRecNo())
                Check.Equal(2, (INT)RecCount())
                Check.False((LOGIC)DbRecordInfo(DBRI_LOCKED))
                Check.Equal(expected, (INT)FieldGet(1))
                DbSelectArea("edits")
                Check.Equal(IIF(writerFirst, 2, 3), FoxRecNo())
                Check.Equal("34", (STRING)GetFldState(-1))
                Check.Equal(1, (INT)FieldGet(1))
                FieldPut(1, 77)
                Check.True(TableUpdate())
                Check.Equal(3, FoxRecNo())
                Check.Equal(3, (INT)RecCount())
                GO 2
                Check.Equal(expected, (INT)FieldGet(1))
            FINALLY
                TableRevert(TRUE, "edits")
            END TRY
        }, FALSE)

    [Fact];
    METHOD BufferingSharedAppendIsolation() AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(3)
            FieldPut(1, 44)
            DbSelectArea("writer")
            INSERT INTO writer VALUES (2)
            DbSelectArea("edits")
            Check.Equal(1, TableRevert())
            Check.Equal(1, (INT)FieldGet(1))
            DbAppend()
            FieldPut(1, 77)
            DbSelectArea("writer")
            Check.True(CursorSetProp("Buffering", 5))
            INSERT INTO writer VALUES (3)
            Check.True(TableUpdate())
            DbSelectArea("edits")
            Check.Equal(1, TableRevert())
            Check.True(Eof())
            Check.Equal(4, FoxRecNo())
        }, FALSE)

    [Theory, InlineData(4, FALSE), InlineData(5, TRUE)];
    METHOD BufferingSharedAppendRevert(mode AS INT, allRows AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(mode)
            DbAppend()
            FieldPut(1, 77)
            DbSelectArea("writer")
            INSERT INTO writer VALUES (88)
            DbSelectArea("edits")
            // Revert before RECCOUNT has refreshed the physical tail.
            Check.Equal(1, TableRevert(allRows))
            Check.True(Eof())
            Check.False(Bof())
            Check.Equal(3, FoxRecNo())
            Check.Equal(0, (INT)FieldGet(1))
            GO BOTTOM
            Check.Equal(88, (INT)FieldGet(1))
        }, FALSE)

    [Theory, InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD BufferingRevertOnlyAppend(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            DbAppend()
            Check.Equal(1, TableRevert())
            Check.True(Eof())
            Check.False(Bof())
            Check.Equal(1, FoxRecNo())
            Check.Equal(0, (INT)RecCount())
        }, FALSE)
END CLASS

END NAMESPACE
