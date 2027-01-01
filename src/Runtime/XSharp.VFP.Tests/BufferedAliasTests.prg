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
    METHOD BufferingSessionMultiLocks() AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE CURSOR edits (id I)
            Check.True(CursorSetProp("Buffering", 5))
            VAR child := DataSession{"child"}
            VAR parent := RuntimeState.SetDataSession(child)
            TRY
                CREATE CURSOR edits (id I)
                Check.Equal(1589u, Check.ThrowsAny<Error>((Action){ => CursorSetProp("Buffering", 5) }):SubCode)
                SET MULTILOCKS ON
                Check.True(CursorSetProp("Buffering", 5))
                DbCloseArea()
                SET MULTILOCKS OFF
            FINALLY
                RuntimeState.SetDataSession(parent)
                DataSession.Close(child)
            END TRY
            Check.Equal("ON", (STRING)Set("MULTILOCKS"))
            Check.Equal(5, (INT)CursorGetProp("Buffering"))
            Check.Equal(1589u, Check.ThrowsAny<Error>((Action){ =>
                SET MULTILOCKS OFF
            }):SubCode)
        }, FALSE)

    [Fact];
    METHOD BufferingSessionAutoIncError() AS VOID
        RunInEmbeddedSqlScope({ =>
            VAR saved := (LOGIC)CursorGetProp("AutoIncError", 0)
            VAR child := DataSession{"child"}
            VAR parent := RuntimeState.DataSession
            TRY
                SET AUTOINCERROR OFF
                RuntimeState.SetDataSession(child)
                CREATE CURSOR edits (id I AUTOINC, qty I)
                Check.Equal(2088u, Check.ThrowsAny<Error>((Action){ =>
                    INSERT INTO edits VALUES (9, 10)
                }):SubCode)
                Check.True(CursorSetProp("AutoIncError", TRUE, 0))
                RuntimeState.SetDataSession(parent)
                Check.False((LOGIC)CursorGetProp("AutoIncError", 0))
                CREATE CURSOR edits (id I AUTOINC, qty I)
                INSERT INTO edits VALUES (9, 10)
                Check.Equal(1, (INT)FieldGet(1))
            FINALLY
                RuntimeState.SetDataSession(parent)
                CursorSetProp("AutoIncError", saved, 0)
                DataSession.Close(child)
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

    PRIVATE STATIC METHOD OpenPair(mode AS INT, writerFirst := FALSE AS LOGIC, uniqueKey := FALSE AS LOGIC, ;
        transactable := FALSE AS LOGIC, indexed := FALSE AS LOGIC) AS VOID
        IF uniqueKey
            CREATE TABLE edits FREE (id I UNIQUE)
        ELSE
            CREATE TABLE edits FREE (id I)
        ENDIF
        INSERT INTO edits VALUES (1)
        IF indexed
            INDEX ON id TAG byid
        ENDIF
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

    [Theory, InlineData(2, TRUE, FALSE, FALSE), InlineData(2, FALSE, FALSE, FALSE), InlineData(2, TRUE, FALSE, TRUE), ;
        InlineData(3, TRUE, FALSE, FALSE), InlineData(3, FALSE, FALSE, FALSE), InlineData(3, TRUE, FALSE, TRUE), ;
        InlineData(3, TRUE, TRUE, FALSE), InlineData(3, FALSE, TRUE, FALSE), InlineData(4, TRUE, FALSE, FALSE), ;
        InlineData(5, TRUE, TRUE, FALSE)];
    METHOD BufferingSharedRowWrites(mode AS INT, writerFirst AS LOGIC, automatic AS LOGIC, flushed AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(mode, writerFirst, FALSE, FALSE, !flushed)
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            VAR conflict := mode == 3 .AND. (!writerFirst .OR. flushed)
            VAR pending := conflict .OR. mode >= 4
            VAR stored := IIF(mode == 2 .AND. (!writerFirst .OR. flushed), 12, 99)
            TRY
                IF !automatic
                    Check.True(RLock("1", "writer"))
                ENDIF
                REPLACE id WITH 12
                DbSelectArea("writer")
                IF automatic .AND. conflict
                    Check.Equal(1585u, Check.ThrowsAny<Error>((Action){ =>
                        REPLACE id WITH 99
                    }):SubCode)
                ELSE
                    REPLACE id WITH 99
                ENDIF
                IF flushed
                    DbCommit()
                ENDIF
                IF !automatic
                    IF conflict
                        Check.Equal(1585u, Check.ThrowsAny<Error>((Action){ => DbUnlock() }):SubCode)
                    ELSE
                        Check.True(DbUnlock())
                    ENDIF
                ENDIF
                Check.Equal("WRITER", Alias())
                Check.Equal(conflict .AND. !automatic, IsRLocked())
                DbSelectArea("edits")
                Check.Equal(IIF(pending, "12", "11"), (STRING)GetFldState(-1))
                Check.Equal(IIF(pending, 12, stored), (INT)FieldGet(1))
                Check.Equal(stored, (INT)CurVal("id"))
            FINALLY
                TableRevert(TRUE, "edits")
                DbUnlock()
            END TRY
            DbCloseArea()
            DbSelectArea("writer")
            DbCloseArea()
            DbUseArea(TRUE, "DBFVFP", path, "reopened", TRUE, FALSE)
            Check.Equal(stored, (INT)FieldGet(1))
            IF !flushed
                OrdSetFocus("byid")
                Check.False(DbSeek(1))
                Check.False(DbSeek(IIF(stored == 12, 99, 12)))
                Check.True(DbSeek(stored))
            ENDIF
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingThreeSharedWrites(indexed AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(3, TRUE, FALSE, FALSE, indexed)
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            Check.True(RLock("1", "writer"))
            REPLACE id WITH 12
            DbUseArea(TRUE, "DBFVFP", path, "newest", TRUE, FALSE)
            Check.True(CursorSetProp("Buffering", 3))
            REPLACE id WITH 76
            DbSelectArea("writer")
            TRY
                REPLACE id WITH 99
                Check.Equal(1585u, Check.ThrowsAny<Error>((Action){ => DbUnlock() }):SubCode)
                Check.True(IsRLocked())
                DbSelectArea("edits")
                Check.Equal(12, (INT)FieldGet(1))
                Check.Equal(IIF(indexed, 1, 76), (INT)CurVal("id"))
                DbSelectArea("newest")
                Check.Equal(IIF(indexed, "12", "11"), (STRING)GetFldState(-1))
            FINALLY
                TableRevert(TRUE, "edits")
                TableRevert(TRUE, "newest")
                DbSelectArea("writer")
                DbUnlock()
            END TRY
            IF indexed
                OrdSetFocus("byid")
                Check.False(DbSeek(76))
                Check.True(DbSeek(99))
            ENDIF
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingSharedRowMemo(transactional AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE sample FREE (qty I, othernum I, note M)
            INSERT INTO sample VALUES (10, 7, "original")
            USE
            USE sample SHARED ALIAS writer
            USE sample AGAIN IN 0 SHARED ALIAS edits
            DbSelectArea("edits")
            IF transactional
                Check.True(MakeTransactable())
            ENDIF
            Check.True(CursorSetProp("Buffering", 3))
            REPLACE qty WITH 12, note WITH "pending"
            IF transactional
                BEGIN TRANSACTION
            ENDIF
            DbSelectArea("writer")
            Check.True(RLock())
            REPLACE othernum WITH 99
            Check.True(DbUnlock())
            Check.False(IsRLocked())
            DbSelectArea("edits")
            Check.Equal("1111", (STRING)GetFldState(-1))
            Check.Equal(10, (INT)FieldGet(1))
            Check.Equal(99, (INT)FieldGet(2))
            Check.Equal("original", (STRING)FieldGet(3))
            IF transactional
                ROLLBACK
                Check.Equal(12, (INT)FieldGet(1))
                Check.Equal(7, (INT)FieldGet(2))
                Check.Equal("pending", (STRING)FieldGet(3))
                Check.Equal(1, TableRevert())
            ENDIF
            USE IN writer
            USE
            USE sample EXCLUSIVE
            Check.Equal(10, (INT)FieldGet(1))
            Check.Equal(IIF(transactional, 7, 99), (INT)FieldGet(2))
            Check.Equal("original", (STRING)FieldGet(3))
        }, FALSE)

    [Fact];
    METHOD BufferingFailedWriterKeepsSiblingEdit() AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(3, TRUE, TRUE)
            DbSelectArea("writer")
            INSERT INTO writer VALUES (2)
            GO 1
            DbSelectArea("edits")
            REPLACE id WITH 12
            DbSelectArea("writer")
            Check.Equal(1884u, Check.ThrowsAny<Error>((Action){ =>
                REPLACE id WITH 2
            }):SubCode)
            Check.False(IsRLocked())
            DbSelectArea("edits")
            Check.Equal("12", (STRING)GetFldState(-1))
            Check.Equal(12, (INT)FieldGet(1))
            Check.Equal(1, (INT)CurVal("id"))
            Check.True(TableUpdate())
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

    [Theory, InlineData(3, FALSE, FALSE), InlineData(5, FALSE, FALSE), InlineData(5, FALSE, TRUE), ;
        InlineData(3, TRUE, FALSE), InlineData(4, TRUE, FALSE), InlineData(5, TRUE, FALSE)];
    METHOD BufferingLockSnapshot(mode AS INT, otherRecord AS LOGIC, pending AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(mode)
            DbSelectArea("writer")
            INSERT INTO writer VALUES (2)
            GO 1
            DbSelectArea("edits")
            Check.Equal(1, (INT)OldVal("id"))
            IF pending
                FieldPut(1, 44)
            ENDIF
            DbSelectArea("writer")
            REPLACE id WITH 22
            DbCommit()
            DbSelectArea("edits")
            Check.False(RLock("99", "edits"))
            Check.True(RLock("0", "edits"))
            Check.Equal(1, (INT)OldVal("id"))
            Check.True(IIF(otherRecord, RLock("2", "edits"), RLock()))
            Check.Equal(IIF(pending, 1, 22), (INT)OldVal("id"))
            Check.Equal(22, (INT)CurVal("id"))
            IF pending
                Check.False(TableUpdate())
                Check.Equal(1585u, ((Error)RuntimeState.LastRddError):SubCode)
                Check.Equal(1, TableRevert())
            ELSE
                FieldPut(1, 44)
                Check.True(TableUpdate())
                Check.Equal(44, (INT)CurVal("id"))
            ENDIF
            DbUnlock()
        }, FALSE)

    [Theory, InlineData(2, FALSE), InlineData(2, TRUE), InlineData(3, FALSE), InlineData(3, TRUE), ;
        InlineData(4, FALSE), InlineData(4, TRUE), InlineData(5, FALSE), InlineData(5, TRUE)];
    METHOD BufferingExternalLock(mode AS INT, fileLock AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(mode)
            VAR optimistic := mode == 3 .OR. mode == 5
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
                Check.False(RLock())
                IF optimistic
                    FieldPut(1, 44)
                    Check.False(TableUpdate())
                ELSE
                    Check.Equal(109u, Check.ThrowsAny<Error>((Action){ =>
                        REPLACE id WITH 44
                    }):SubCode)
                ENDIF
                LOCAL ARRAY errors[1]
                Check.Equal(1, (INT)AError(errors))
                Check.Equal(109, (INT)errors[1])
                Check.Equal("Record is in use by another user.", (STRING)errors[2])
                Check.True(IsNull(errors[3]))
                Check.Equal((INT)Select("edits"), (INT)errors[4])
                Check.Equal(IIF(optimistic, 44, 1), (INT)FieldGet(1))
                Check.Equal(1, (INT)CurVal("id"))
            FINALLY
                RuntimeState.SetDataSession(observer)
                observer:CloseAll()
                RuntimeState.SetDataSession(session)
                RuntimeState.LockTries := tries
            END TRY
            IF !optimistic
                FieldPut(1, 44)
            ENDIF
            Check.True(TableUpdate())
            Check.Equal(44, (INT)CurVal("id"))
        }, FALSE)

    PRIVATE STATIC METHOD CheckExternalLock(path AS STRING, available AS LOGIC) AS VOID
        VAR session := RuntimeState.DataSession
        VAR observer := DataSession{"external lock"}
        VAR tries := RuntimeState.LockTries
        TRY
            RuntimeState.SetDataSession(observer)
            RuntimeState.LockTries := 1
            Check.True(DbUseArea(TRUE, "DBFVFP", path, "observer", TRUE, FALSE))
            Check.Equal(available, (LOGIC)DbRLock(1))
        FINALLY
            observer:CloseAll()
            RuntimeState.SetDataSession(session)
            RuntimeState.LockTries := tries
        END TRY

    [Theory, InlineData(2, FALSE), InlineData(2, TRUE), InlineData(4, FALSE), InlineData(4, TRUE)];
    METHOD BufferingCloseLockOwner(mode AS INT, promote AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(mode)
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            FieldPut(1, 44)
            DbSelectArea("writer")
            IF promote
                Check.True(RLock())
            ENDIF
            Check.True(DbCloseArea("edits"))
            Check.False(Used("edits"))
            GO 1
            Check.Equal(IIF(mode == 2, 44, 1), (INT)FieldGet(1))
            Check.Equal(promote .OR. mode == 4, IsRLocked())
            CheckExternalLock(path, !promote .AND. mode == 2)
            DbUnlock()
            Check.False(IsRLocked())
            CheckExternalLock(path, TRUE)
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingDetachedLock(fileLock AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(4)
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            DbSelectArea("writer")
            Check.True(IIF(fileLock, FLock(), RLock()))
            Check.True(DbCloseArea())
            DbSelectArea(2)
            CREATE CURSOR writer (name C(8))
            DbSelectArea("edits")
            Check.True(IIF(fileLock, IsFLocked(), IsRLocked()))
            CheckExternalLock(path, FALSE)
            FieldPut(1, 44)
            Check.True(TableUpdate())
            Check.Equal(44, (INT)CurVal("id"))
            Check.True(DbUseArea(TRUE, "DBFVFP", path, "third", TRUE, FALSE))
            Check.True(DbCloseArea("edits"))
            Check.True(IIF(fileLock, IsFLocked(), IsRLocked()))
            CheckExternalLock(path, FALSE)
            Check.True(DbCloseArea())
            CheckExternalLock(path, TRUE)
        }, FALSE)

    [Theory, InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD BufferingUnlockFromSibling(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(mode)
            Check.True(RLock())
            FieldPut(1, 44)
            DbSelectArea("writer")
            Check.True(DbUnlock())
            Check.Equal("WRITER", Alias())
            Check.False(IsRLocked())
            DbSelectArea("edits")
            Check.False(IsRLocked())
            Check.Equal(IIF(mode < 4, 0, 1), TableRevert())
            Check.Equal(IIF(mode < 4, 44, 1), (INT)FieldGet(1))
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingExplicitReplaceLock(fileLock AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(1)
            Check.True(IIF(fileLock, FLock(), RLock()))
            REPLACE id WITH 42
            Check.True(IIF(fileLock, IsFLocked(), IsRLocked()))
            DbSelectArea("writer")
            Check.True(DbUnlock())
            Check.False(IsRLocked())
            Check.False(IsFLocked())
            GO 1
            Check.Equal(42, (INT)FieldGet(1))
        }, FALSE)

    [Fact];
    METHOD BufferingRecordListFailure() AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(4)
            DbSelectArea("writer")
            INSERT INTO writer VALUES (2)
            DbSelectArea("edits")
            FieldPut(1, 44)
            Check.False(RLock("1,2,99", "writer"))
            Check.True(IsRLocked(1))
            Check.False(IsRLocked(2))
            Check.Equal(1, TableRevert())
            Check.False(IsRLocked(1))
            FieldPut(1, 55)
            Check.True(RLock("1,2", "writer"))
            Check.Equal(1, TableRevert())
            Check.True(IsRLocked(1))
            Check.True(IsRLocked(2))
            UNLOCK RECORD 2 IN edits
            Check.True(IsRLocked(1))
            Check.False(IsRLocked(2))
            UNLOCK RECORD 1 IN writer
            Check.False(IsRLocked(1))
            Check.Equal("EDITS", Alias())
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingLockUpgrade(header AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(4, FALSE, FALSE, TRUE)
            VAR number := IIF(header, 0, 1)
            Check.True(RLock(IIF(header, "0", "1"), "writer"))
            BEGIN TRANSACTION
                Check.False(FLock())
                Check.Equal(1594u, ((Error)RuntimeState.LastRddError):SubCode)
                Check.True(IsRLocked(number))
                DbUnlock()
                Check.False(FLock())
                Check.Equal(1594u, ((Error)RuntimeState.LastRddError):SubCode)
            ROLLBACK
            Check.True(IsRLocked(number))
            Check.True(FLock())
            Check.True(IsFLocked("writer"))
            Check.False(IsRLocked(number))
            UNLOCK RECORD 1 IN writer
            Check.False(IsFLocked())
        }, FALSE)

    [Theory, InlineData(0), InlineData(1), InlineData(2)];
    METHOD BufferingReacquireDetachedLock(kind AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(4, FALSE, FALSE, TRUE)
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            BEGIN TRANSACTION
                DbSelectArea("writer")
                Check.True(IIF(kind == 2, FLock(), RLock(kind:ToString(), "writer")))
                Check.True(DbUnlock())
                Check.True(DbCloseArea("writer"))
                DbSelectArea("edits")
                IF kind == 2
                    Check.True(FLock())
                ELSE
                    Check.False(RLock(kind:ToString() + ",99", "edits"))
                    Check.False(IsRLocked(kind))
                    Check.True(RLock(kind:ToString(), "edits"))
                ENDIF
            END TRANSACTION
            Check.True(IIF(kind == 2, IsFLocked(), IsRLocked(kind)))
            IF kind != 0
                CheckExternalLock(path, FALSE)
            ENDIF
            Check.True(DbUnlock())
            Check.False(IIF(kind == 2, IsFLocked(), IsRLocked(kind)))
            CheckExternalLock(path, TRUE)
        }, FALSE)

    [Fact];
    METHOD BufferingHeaderLockOwner() AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(4)
            Check.True(RLock("0,1", "writer"))
            Check.True(IsRLocked(0))
            Check.True(DbCloseArea("writer"))
            Check.True(IsRLocked(0))
            UNLOCK RECORD 0
            Check.False(IsRLocked(0))
            Check.True(IsRLocked(1))
            DbUnlockAll()
            Check.False(IsRLocked(1))
        }, FALSE)

    [Theory, InlineData(TRUE, TRUE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE), InlineData(FALSE, FALSE)];
    METHOD BufferingNoWriteLockRollback(fileLock AS LOGIC, preexisting AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(4, FALSE, FALSE, TRUE)
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            FOR VAR depth := 1 TO 2
                IF preexisting
                    Check.True(IIF(fileLock, FLock(), RLock()))
                ENDIF
                BEGIN TRANSACTION
                IF depth == 2
                    BEGIN TRANSACTION
                ENDIF
                IF preexisting
                    DbUnlock()
                ELSE
                    Check.True(IIF(fileLock, FLock(), RLock()))
                ENDIF
                Check.Equal(!preexisting, IIF(fileLock, IsFLocked(), IsRLocked()))
                CheckExternalLock(path, FALSE)
                ROLLBACK
                Check.Equal(preexisting, IIF(fileLock, IsFLocked(), IsRLocked()))
                IF depth == 2
                    END TRANSACTION
                ENDIF
                CheckExternalLock(path, !preexisting)
                DbUnlock()
            NEXT
        }, FALSE)

    [Theory, InlineData(TRUE, TRUE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE), InlineData(FALSE, FALSE)];
    METHOD BufferingDetachedLockTransaction(fileLock AS LOGIC, publish AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(4, FALSE, FALSE, TRUE)
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            DbSelectArea("writer")
            Check.True(IIF(fileLock, FLock(), RLock()))
            BEGIN TRANSACTION
                DbSelectArea("edits")
                FieldPut(1, 44)
                Check.True(TableUpdate())
                Check.True(DbCloseArea("writer"))
                Check.True(IIF(fileLock, IsFLocked(), IsRLocked()))
                Check.True(DbUnlock())
                Check.False(IIF(fileLock, IsFLocked(), IsRLocked()))
                CheckExternalLock(path, FALSE)
            IF publish
                END TRANSACTION
            ELSE
                ROLLBACK
            ENDIF
            Check.Equal(!publish, IIF(fileLock, IsFLocked(), IsRLocked()))
            CheckExternalLock(path, publish)
            Check.Equal(IIF(publish, 44, 1), (INT)FieldGet(1))
            DbUnlockAll()
            CheckExternalLock(path, TRUE)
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

    [Theory, InlineData(4, TRUE), InlineData(4, FALSE), InlineData(5, TRUE), InlineData(5, FALSE)];
    METHOD BufferingSiblingValidatesTableAppend(mode AS INT, duplicate AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(mode, mode == 5, TRUE)
            TRY
                DbAppend()
                FieldPut(1, IIF(duplicate, 1, 12))
                Check.Equal(0, (INT)GetNextModified(0, "edits", TRUE))
                DbSelectArea("writer")
                Check.Equal(!duplicate, DbAppend())
                IF duplicate
                    Check.Equal(1884u, ((Error)RuntimeState.LastRddError):SubCode)
                    Check.False(IsRLocked())
                ELSE
                    DbUnlock()
                ENDIF
                Check.Equal("WRITER", Alias())
                Check.Equal(2, FoxRecNo())
                Check.Equal(2, (INT)RecCount())
                Check.Equal(0, (INT)FieldGet(1))
                DbSelectArea("edits")
                Check.Equal(-1, FoxRecNo())
                Check.Equal("34", (STRING)GetFldState(-1))
                Check.Equal(IIF(duplicate, 0, -1), (INT)GetNextModified(0, "edits", TRUE))
                Check.Equal(!duplicate, IndexSeek(12, FALSE, "edits", "id"))
            FINALLY
                TableRevert(TRUE, "edits")
            END TRY
        }, FALSE)

    [Fact];
    METHOD BufferingSiblingIgnoresExistingRow() AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenPair(5, TRUE, TRUE)
            DbAppend()
            FieldPut(1, 12)
            GO 1
            FieldPut(1, 19)
            DbSelectArea("writer")
            Check.True(DbAppend())
            DbUnlock()
            DbSelectArea("edits")
            Check.Equal(-1, (INT)GetNextModified(0, "edits", TRUE))
            Check.False(IndexSeek(19, FALSE, "edits", "id"))
            Check.Equal(2, TableRevert(TRUE))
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
