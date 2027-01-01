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

    [Theory, InlineData(2, TRUE), InlineData(3, FALSE), InlineData(4, TRUE), InlineData(5, FALSE)];
    METHOD BufferedDatabaseCandidate(mode AS INT, autoOpen AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE DATABASE tagdata
            CREATE TABLE edits (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            INSERT INTO edits VALUES (2, 22)
            INDEX ON id TAG byid CANDIDATE
            CLOSE DATABASES ALL
            RuntimeState.AutoOpen := autoOpen
            USE edits EXCLUSIVE
            GO 2
            Check.True(CursorSetProp("Buffering", mode))
            FieldPut(1, 1)
            Check.False(TableUpdate(1))
            LOCAL ARRAY errors[1]
            Check.Equal(1, (INT)AError(errors))
            Check.Equal(1884, (INT)errors[1])
            Check.Equal("BYID", (STRING)errors[3])
            Check.Equal(2, RecNo())
            Check.Equal(2, (INT)OldVal("id"))
            Check.Equal(1, (INT)FieldGet(1))
            FieldPut(1, 3)
            Check.True(TableUpdate(1))
            Check.True(Seek(3, "edits", "byid"))
            Check.Equal(22, (INT)FieldGet(2))
            IF mode == 5
                FieldPut(1, 1)
                DELETE TAG byid
                Check.Equal(2, (INT)GetNextModified(0))
                Check.True(TableUpdate(1))
            ENDIF
            CLOSE DATABASES ALL
            USE edits EXCLUSIVE
            GO 2
            Check.Equal(IIF(mode == 5, 1, 3), (INT)FieldGet(1))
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
            Check.Equal(11u, Check.ThrowsAny<Error>((Action){ => TableUpdate(0, 1) }):SubCode)
            Check.Equal(4, (INT)CurVal("id"))
            Check.False(TableUpdate())
            Check.Equal(1585u, ((Error)RuntimeState.LastRddError):SubCode)
            LOCAL ARRAY errors[1]
            Check.Equal(1, (INT)AError(errors))
            Check.Equal(1585, (INT)errors[1])
            Check.Equal("Update conflict in cursor 'EDITS'.", (STRING)errors[2])
            Check.Equal("EDITS", (STRING)errors[3])
            Check.Equal((INT)Select("edits"), (INT)errors[4])
            Check.True(IsNull(errors[5]))
            LOCAL ARRAY rejected[2,2]
            rejected[1] := "notAnArrayName"
            Check.False(TableUpdate(2, FALSE, "edits", rejected))
            Check.Equal(1, (INT)ALen(rejected))
            Check.Equal(0, (INT)ALen(rejected, 2))
            Check.Equal(1, (INT)rejected[1])
            Check.Equal(33, (INT)FieldGet(2))
            Check.True(TableUpdate(0, TRUE))
            DbSelectArea("other")
            GO TOP
            Check.Equal(1, (INT)FieldGet(1))
            Check.Equal(33, (INT)FieldGet(2))
        }, FALSE)

    [Fact];
    METHOD BufferingNestedRollback() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            SET MULTILOCKS ON
            Check.True(MakeTransactable())
            Check.True(CursorSetProp("Buffering", 5))
            FieldPut(2, 31)
            DbAppend()
            FieldPut(1, 2)
            FieldPut(2, 33)
            Check.Equal(-1, RecNo())
            Check.Equal("344", (STRING)GetFldState(-1))
            Check.Equal(2, (INT)RecCount())
            GO TOP
            BEGIN TRANSACTION
                FieldPut(2, 41)
                Check.True(TableUpdate(1))
                GO TOP
                FieldPut(2, 51)
                BEGIN TRANSACTION
                    FieldPut(2, 61)
                    Check.True(TableUpdate(1))
                    FieldPut(2, 71)
                ROLLBACK
                Check.Equal(51, (INT)FieldGet(2))
                Check.Equal(41, (INT)OldVal("qty"))
            ROLLBACK
            Check.Equal(31, (INT)FieldGet(2))
            Check.Equal(11, (INT)OldVal("qty"))
            Check.Equal(-1, (INT)GetNextModified(1))
            DbGoTo(-1)
            Check.Equal(33, (INT)FieldGet(2))
            Check.Equal(2, TableRevert(TRUE))
            Check.Equal(1, (INT)RecCount())
        }, FALSE)

    [Theory, InlineData(1), InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD BufferingRecNo(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (1)
            VAR area := DbGetSelect()
            Check.True(CursorSetProp("Buffering", mode))
            APPEND BLANK
            FieldPut(1, 2)
            VAR first := RecNo()
            Check.Equal(IIF(mode >= 4, -1, 2), first)
            APPEND BLANK
            FieldPut(1, 3)
            VAR second := IIF(mode >= 4, -2, 3)
            Check.Equal(second, RecNo())
            Check.Equal(mode >= 4, RecNo() < 0)
            Check.Equal(mode >= 4, (LOGIC)Evaluate("RECNO() < 0"))
            Check.Equal(3u, XSharp.RT.Functions.RecNo())

            CREATE CURSOR other (id I)
            VAR caller := DbGetSelect()
            Check.Equal(second, RecNo("edits"))
            Check.Equal(second, RecNo(area))
            Check.Equal(second, (INT)Eval(MCompile("{|a| RECNO(a)}"), "edits"))
            Check.Equal(3u, XSharp.RT.Functions.RecNo("edits"))
            Check.Equal(caller, DbGetSelect())
            Check.Equal(1, RecNo())

            DbSelectArea(area)
            DbGoTo(first)
            Check.Equal(2, (INT)FieldGet(1))
            Check.Equal(first, RecNo())
        }, FALSE)

    [Fact];
    METHOD BufferingRecNoAreas() AS VOID
        RunInEmbeddedSqlScope({ =>
            SELECT 0
            VAR area := DbGetSelect()
            Check.Equal(0, RecNo())
            Check.Equal(0, RecNo(area))
            Check.Equal(13u, Check.ThrowsAny<Error>((Action){ => RecNo("missing") }):SubCode)
            Check.Equal(17u, Check.ThrowsAny<Error>((Action){ => RecNo(-1) }):SubCode)
            Check.Equal(17u, Check.ThrowsAny<Error>((Action){ => RecNo(32768) }):SubCode)
            Check.Equal(17u, Check.ThrowsAny<Error>((Action){ => RecNo(TRUE) }):SubCode)
            Check.Equal(area, DbGetSelect())
        }, FALSE)

    [Fact];
    METHOD BufferingAppend() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I AUTOINC NEXTVALUE 10 STEP 2, qty I)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            DbAppend()
            Check.Equal(10, (INT)FieldGet(1))
            Check.Equal(1, TableRevert())
            INSERT INTO edits (qty) VALUES (42)
            Check.Equal(12, (INT)FieldGet(1))
            Check.Equal(-1, RecNo())
            Check.True(TableUpdate())
            Check.Equal(1, RecNo())
            Check.Equal(12, (INT)FieldGet(1))
            Check.Equal(42, (INT)FieldGet(2))
            DbAppend()
            Check.Equal(14, (INT)FieldGet(1))
        }, FALSE)

    [Fact];
    METHOD BufferingOrder() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            INSERT INTO edits VALUES (2, 22)
            INDEX ON qty TAG xqty
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            GO TOP
            FieldPut(2, 77)
            Check.False(DbSeek(11))
            Check.True(DbSeek(77))
            INSERT INTO edits VALUES (3, 44)
            Check.True(DbSeek(44))
            Check.Equal(-1, RecNo())
            GO TOP
            Check.Equal(22, (INT)FieldGet(2))
            SKIP
            Check.Equal(44, (INT)FieldGet(2))
            SKIP
            Check.Equal(77, (INT)FieldGet(2))
            Check.Equal(2, TableRevert(TRUE))
            Check.True(DbSeek(11))
            Check.False(DbSeek(44))
        }, FALSE)

    [Theory, InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD BufferingLocks(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE TABLE edits FREE (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            INSERT INTO edits VALUES (2, 22)
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            DbCloseArea()
            DbUseArea(TRUE, "DBFVFP", path, "edits", TRUE, FALSE)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            FieldPut(2, 44)
            Check.Equal(mode == 2 .OR. mode == 4, (LOGIC)DbRecordInfo(DBRI_LOCKED))
            GO 2
            GO TOP
            Check.Equal(44, (INT)FieldGet(2))
            Check.Equal(IIF(mode < 4, 44, 11), (INT)CurVal("qty"))
            Check.Equal(IIF(mode < 4, 0, 1), TableRevert(TRUE))
            Check.False((LOGIC)DbRecordInfo(DBRI_LOCKED))
            Check.True(RLock())
            FieldPut(2, 99)
            Check.True(TableUpdate())
            Check.True((LOGIC)DbRecordInfo(DBRI_LOCKED))
            DbUnlock()
        }, FALSE)

    [Fact];
    METHOD BufferingBatchFailures() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE TABLE edits FREE (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            INSERT INTO edits VALUES (2, 22)
            INSERT INTO edits VALUES (3, 33)
            INSERT INTO edits VALUES (4, 44)
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            DbCloseArea()
            DbUseArea(TRUE, "DBFVFP", path, "edits", TRUE, FALSE)
            DbUseArea(TRUE, "DBFVFP", path, "other", TRUE, FALSE)
            SET MULTILOCKS ON
            DbSelectArea("edits")
            Check.True(CursorSetProp("Buffering", 5))
            FOR VAR number := 1 TO 4
                DbGoTo(number)
                FieldPut(2, 50 + number)
            NEXT
            DbSelectArea("other")
            FOR VAR number := 1 TO 3 STEP 2
                DbGoTo(number)
                Check.True(RLock())
                FieldPut(2, 99)
                DbUnlock()
            NEXT
            DbSelectArea("edits")
            LOCAL ARRAY rejected[1]
            Check.False(TableUpdate(1, FALSE, "edits", "rejected"))
            Check.Equal(-1, (INT)rejected[1])
            Check.Equal(1, RecNo())
            Check.Equal(2, (INT)GetNextModified(1))
            PRIVATE failedRows := XSharp.__FoxArray{1}
            Check.False(TableUpdate(2, FALSE, "edits", "failedRows"))
            Check.Equal(4, RecNo())
            Check.Equal(1, (INT)failedRows[1])
            Check.Equal(3, (INT)failedRows[2])
            Check.Equal(0, (INT)ALen(failedRows, 2))
            Check.Equal(3, (INT)GetNextModified(1))
            DbSelectArea("other")
            Check.False(TableUpdate(2, FALSE, "edits", rejected))
            Check.Equal((INT)Select("other"), (INT)Select())
            Check.Equal(2, (INT)ALen(rejected))
            Check.Equal(0, (INT)ALen(rejected, 2))
            Check.Equal(1, (INT)rejected[1])
            Check.Equal(3, (INT)rejected[2])
            DbSelectArea("edits")
            GO 2
            Check.Equal(52, (INT)CurVal("qty"))
            Check.True(TableUpdate(2, TRUE, "edits", rejected))
            Check.Equal(1, (INT)ALen(rejected))
            Check.Equal(1, (INT)ALen(rejected, 2))
            Check.Equal(-1, (INT)rejected[1])
            Check.Equal(3, RecNo())
            GO TOP
            DbDelete()
            Check.True(TableUpdate())
            Check.True(Deleted())
            DbRecall()
            Check.True(TableUpdate())
            Check.False(Deleted())
        }, FALSE)

    [Theory, InlineData(4, FALSE), InlineData(4, TRUE), InlineData(5, FALSE), InlineData(5, TRUE)];
    METHOD BufferingBatchLockFailure(mode AS INT, force AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE edits FREE (id I, qty I)
            INSERT INTO edits VALUES (1, 10)
            INSERT INTO edits VALUES (2, 20)
            INSERT INTO edits VALUES (3, 30)
            USE
            USE edits SHARED
            Check.True(CursorSetProp("Buffering", mode))
            FOR VAR number := 1 TO 3
                DbGoTo(number)
                FieldPut(2, 10 * number + 1)
            NEXT
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            VAR session := RuntimeState.DataSession
            VAR observer := DataSession{"batch lock"}
            VAR tries := RuntimeState.LockTries
            TRY
                IF mode == 4
                    UNLOCK RECORD 2
                ELSE
                    RuntimeState.SetDataSession(observer)
                    DbUseArea(TRUE, "DBFVFP", path, "reader", TRUE, FALSE)
                    GO 2
                    Check.True(RLock())
                    RuntimeState.SetDataSession(session)
                    RuntimeState.LockTries := 1
                ENDIF
                LOCAL ARRAY rejected[1], errors[1]
                Check.False(TableUpdate(2, force, "edits", "rejected"))
                Check.Equal(1, (INT)AError(errors))
                Check.Equal(IIF(mode == 4, 1502, 109), (INT)errors[1])
                Check.Equal(-1, (INT)rejected[1])
                Check.Equal(2, RecNo())
                Check.Equal(2, TableRevert(TRUE))
            FINALLY
                RuntimeState.SetDataSession(observer)
                observer:CloseAll()
                RuntimeState.SetDataSession(session)
                RuntimeState.LockTries := tries
            END TRY
            USE
            USE edits EXCLUSIVE
            Check.Equal(11, (INT)FieldGet(2))
            GO 2
            Check.Equal(20, (INT)FieldGet(2))
            GO 3
            Check.Equal(30, (INT)FieldGet(2))
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingBatchCandidateFailure(withArray AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE edits FREE (id I, qty I)
            INSERT INTO edits VALUES (1, 10)
            INSERT INTO edits VALUES (2, 20)
            INSERT INTO edits VALUES (3, 30)
            INSERT INTO edits VALUES (4, 40)
            INDEX ON id TAG idx CANDIDATE
            USE
            USE edits SHARED
            USE edits AGAIN IN 0 SHARED ALIAS writer
            Check.True(CursorSetProp("Buffering", 5))
            GO 1
            REPLACE qty WITH 11
            GO 2
            REPLACE id WITH 5
            GO 3
            REPLACE qty WITH 55
            DbSelectArea("writer")
            GO 1
            REPLACE qty WITH 99
            GO 4
            REPLACE id WITH 5
            DbCloseArea()
            DbSelectArea("edits")
            // The hard failure supersedes the earlier conflict list.
            LOCAL ARRAY rejected[1], errors[1]
            IF withArray
                Check.False(TableUpdate(2, FALSE, "edits", rejected))
                Check.Equal(1, (INT)ALen(rejected, 2))
                Check.Equal(-1, (INT)rejected[1])
            ELSE
                Check.False(TableUpdate(2))
            ENDIF
            Check.Equal(1, (INT)AError(errors))
            Check.Equal(1884, (INT)errors[1])
            Check.Equal(2, RecNo())
            Check.Equal(3, TableRevert(TRUE))
            USE
            USE edits EXCLUSIVE
            Check.Equal(99, (INT)FieldGet(2))
            GO 2
            Check.Equal(2, (INT)FieldGet(1))
            GO 3
            Check.Equal(30, (INT)FieldGet(2))
        }, FALSE)

    [Fact];
    METHOD BufferingPartialAppend() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I UNIQUE)
            SET MULTILOCKS ON
            Check.True(MakeTransactable())
            Check.True(CursorSetProp("Buffering", 5))
            INSERT INTO edits VALUES (1)
            INSERT INTO edits VALUES (2)
            INSERT INTO edits VALUES (3)
            DbGoTo(-2)
            BEGIN TRANSACTION
                Check.True(TableUpdate())
                Check.Equal(1, RecNo())
                Check.Equal(2, (INT)FieldGet(1))
                DbGoTo(-1)
                Check.Equal(1, (INT)FieldGet(1))
                Check.Equal(-3, (INT)GetNextModified(-1))
            ROLLBACK
            Check.Equal(-2, (INT)GetNextModified(-1))
            DbGoTo(-2)
            Check.Equal(2, (INT)FieldGet(1))
            FieldPut(1, 1)
            Check.False(TableUpdate(2))
            Check.Equal(-2, RecNo())
            Check.Equal(1, (INT)FieldGet(1))
            FieldPut(1, 4)
            Check.True(TableUpdate(1))
            Check.Equal(3, (INT)RecCount())
            GO 2
            Check.Equal(4, (INT)FieldGet(1))
            Check.Equal(0, (INT)GetNextModified(0))
        }, FALSE)

    [Fact];
    METHOD BufferingTransactionBoundaries() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I NULL)
            INSERT INTO edits VALUES (1, .NULL.)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            BEGIN TRANSACTION
                FieldPut(2, 22)
            ROLLBACK
            Check.Equal(22, (INT)FieldGet(2))
            Check.True(IsNull(OldVal("qty")))
            Check.Equal(1, TableRevert())
            Check.True(IsNull(FieldGet(2)))
            Check.True(CursorSetProp("Buffering", 3))
            Check.True(MakeTransactable())
            Check.True(CursorSetProp("Buffering", 5))
            BEGIN TRANSACTION
                FieldPut(2, 33)
                Check.Equal(1593u, Check.Throws<Error>((Action){ => TableRevert(TRUE) }):SubCode)
                Check.Equal(1593u, Check.Throws<RddError>((Action){ => CursorSetProp("Buffering", 1) }):SubCode)
            END TRANSACTION
            Check.Equal(33, (INT)FieldGet(2))
            Check.True(IsNull(CurVal("qty")))
            BEGIN TRANSACTION
                BEGIN TRANSACTION
                    Check.True(TableUpdate())
                END TRANSACTION
                Check.Equal(33, (INT)CurVal("qty"))
            ROLLBACK
            Check.Equal(33, (INT)FieldGet(2))
            Check.True(IsNull(CurVal("qty")))
            Check.True(TableUpdate())
            Check.Equal(33, (INT)CurVal("qty"))
        }, FALSE)

    [Theory, InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD BufferingFlush(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE TABLE physical FREE (id I, qty I)
            INSERT INTO physical VALUES (1, 11)
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            DbAppend()
            FieldPut(1, 2)
            DbCommit()
            DbSkip(0)
            Check.Equal(2, (INT)RecCount())
            Check.Equal(1, TableRevert(TRUE))
            Check.Equal(1, (INT)RecCount())
            DbCloseArea()
            DbUseArea(TRUE, "DBFVFP", path, "reopened", FALSE, FALSE)
            Check.Equal(1, (INT)RecCount())
            Check.Equal(11, (INT)FieldGet(2))
        }, FALSE)

    [Fact];
    METHOD BufferingMemoConflict() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE TABLE edits FREE (id I, note M)
            INSERT INTO edits VALUES (1, "abc")
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            DbCloseArea()
            DbUseArea(TRUE, "DBFVFP", path, "edits", TRUE, FALSE)
            DbUseArea(TRUE, "DBFVFP", path, "other", TRUE, FALSE)
            SET MULTILOCKS ON
            DbSelectArea("edits")
            Check.True(CursorSetProp("Buffering", 5))
            FieldPut(1, 9)
            DbSelectArea("other")
            Check.True(RLock())
            FieldPut(2, "xyz")
            DbUnlock()
            DbSelectArea("edits")
            Check.False(TableUpdate())
            Check.Equal(1585u, ((Error)RuntimeState.LastRddError):SubCode)
            Check.Equal("abc", (STRING)OldVal("note"))
            Check.Equal("xyz", (STRING)CurVal("note"))
            Check.Equal(9, (INT)FieldGet(1))
            Check.Equal(1, TableRevert())
            Check.Equal("xyz", (STRING)FieldGet(2))
        }, FALSE)

    [Fact];
    METHOD BufferingRetainedLocks() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE TABLE edits FREE (id I UNIQUE, qty I)
            INSERT INTO edits VALUES (1, 11)
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            DbCloseArea()
            DbUseArea(TRUE, "DBFVFP", path, "edits", TRUE, FALSE)
            SET MULTILOCKS ON
            Check.True(MakeTransactable())
            Check.True(CursorSetProp("Buffering", 4))
            REPLACE qty WITH 45
            Check.True((LOGIC)DbRecordInfo(DBRI_LOCKED))
            BEGIN TRANSACTION
                Check.True(TableUpdate())
                Check.False((LOGIC)DbRecordInfo(DBRI_LOCKED))
            ROLLBACK
            Check.True((LOGIC)DbRecordInfo(DBRI_LOCKED))
            Check.Equal(45, (INT)FieldGet(2))
            Check.Equal(1, TableRevert())
            Check.False((LOGIC)DbRecordInfo(DBRI_LOCKED))
            Check.True(SetFldState(2, 2))
            Check.True((LOGIC)DbRecordInfo(DBRI_LOCKED))
            DbUnlock()
            Check.False((LOGIC)DbRecordInfo(DBRI_LOCKED))
            REPLACE qty WITH 46
            Check.True((LOGIC)DbRecordInfo(DBRI_LOCKED))
            Check.True(TableUpdate())
            Check.False((LOGIC)DbRecordInfo(DBRI_LOCKED))
        }, FALSE)

    [Theory, InlineData("stage.record"), InlineData("stage.memo"), InlineData("stage.key")];
    METHOD BufferingRetry(operation AS STRING) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I UNIQUE, note M)
            SET MULTILOCKS ON
            Check.True(MakeTransactable())
            Check.True(CursorSetProp("Buffering", 5))
            INSERT INTO edits VALUES (1, "abc")
            BEGIN TRANSACTION
                USING VAR fault := TransactionFault{operation}
                Check.False(TableUpdate())
                Check.Equal(-1, RecNo())
                Check.Equal(1, (INT)RecCount())
                Check.True(TableUpdate())
                Check.Equal(1, RecNo())
            END TRANSACTION
            Check.Equal(1, (INT)RecCount())
            Check.Equal("abc", (STRING)FieldGet(2))
        }, FALSE)

    [Fact];
    METHOD BufferingPublishedAppend() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE TABLE edits FREE (id I)
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            DbCloseArea()
            DbUseArea(TRUE, "DBFVFP", path, "edits", TRUE, FALSE)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            INSERT INTO edits VALUES (7)
            USING VAR fault := TransactionFault{"buffer.unlock"}
            Check.False(TableUpdate())
            Check.Equal(0, (INT)GetNextModified(0))
            Check.True(TableUpdate())
            Check.Equal(1, (INT)RecCount())
            Check.Equal(7, (INT)FieldGet(1))
            Check.False((LOGIC)DbRecordInfo(DBRI_LOCKED))
        }, FALSE)

    [Fact];
    METHOD BufferingValidation() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I UNIQUE, qty I CHECK qty <> 77, CHECK qty <> 66)
            INSERT INTO edits VALUES (1, 11)
            Check.Equal(11, (INT)OldVal("qty"))
            Check.Equal(12, (INT)CurVal("qty + 1"))
            INSERT INTO edits VALUES (2, 22)
            GO TOP
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            Check.Equal(1582u, Check.ThrowsAny<Error>((Action){ => FieldPut(2, 77) }):SubCode)
            Check.Equal(77, (INT)FieldGet(2))
            Check.Equal(12, (INT)OldVal("edits.qty + 1"))
            Check.False(TableUpdate())
            FieldPut(2, 66)
            Check.Equal(0, (INT)GetNextModified(0, "edits", TRUE))
            Check.Equal(1583u, Check.ThrowsAny<Error>((Action){ => GetNextModified(0) }):SubCode)
            Check.Equal(1583u, Check.ThrowsAny<Error>((Action){ => DbGoTo(2) }):SubCode)
            Check.Equal(1, RecNo())
            FieldPut(2, 44)
            FieldPut(1, 2)
            Check.Equal(1884u, Check.ThrowsAny<Error>((Action){ => DbGoTo(2) }):SubCode)
            Check.Equal(1, RecNo())
            FieldPut(1, 3)
            Check.Equal(1, (INT)GetNextModified(0))
            GO 2
            Check.Equal(1, (INT)GetNextModified(0, "edits", TRUE))
            Check.True(TableUpdate(1))
        }, FALSE)

    [Theory, InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD BufferingIndexSeek(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            INSERT INTO edits VALUES (2, 22)
            INDEX ON id TAG idx
            GO TOP
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            SKIP -1
            Check.True(Bof())
            FieldPut(2, 77)
            Check.True(IndexSeek(2, FALSE, "edits", "idx"))
            Check.False(Bof())
            Check.False(IndexSeek(9, FALSE, "edits", "idx"))
            Check.Equal(1, RecNo())
            Check.Equal("112", (STRING)GetFldState(-1))
            Check.Equal(11, (INT)CurVal("qty"))
            Check.Equal(1, TableRevert())
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingHiddenKeys(descending AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (1, 10)
            INSERT INTO edits VALUES (2, 20)
            INSERT INTO edits VALUES (3, 20)
            INSERT INTO edits VALUES (4, 30)
            IF descending
                INDEX ON qty TAG idx DESCENDING
            ELSE
                INDEX ON qty TAG idx
            ENDIF
            SET MULTILOCKS ON
            SET DELETED ON
            Check.True(CursorSetProp("Buffering", 5))
            GO 2
            DbDelete()
            Check.True(DbSeek(20))
            Check.Equal(3, RecNo())
            DbDelete()
            Check.False(DbSeek(20, FALSE))
            Check.True(Eof())
            Check.False(DbSeek(20, TRUE))
            Check.Equal(IIF(descending, 1, 4), RecNo())
            DbSetFilter({ => (INT)FieldGet(1) != 4 }, "id <> 4")
            Check.False(DbSeek(30, FALSE))
            Check.True(Eof())
            GO TOP
            Check.Equal(1, RecNo())
            GO BOTTOM
            Check.Equal(1, RecNo())
            DbClearFilter()
        }, FALSE)

    [Theory, InlineData(2), InlineData(3)];
    METHOD BufferingModeTransitions(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (1)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            Check.Equal(1589u, Check.Throws<Error>((Action){ =>
                SET MULTILOCKS OFF
            }):SubCode)
            Check.Equal("ON", (STRING)Set("MULTILOCKS"))
            FieldPut(1, 2)
            Check.True(CursorSetProp("Buffering", mode))
            Check.Equal(2, (INT)CurVal("id"))
            Check.True(CursorSetProp("Buffering", 5))
            FieldPut(1, 3)
            Check.Equal(11u, Check.Throws<Error>((Action){ => SetFldState(1, 3) }):SubCode)
            Check.True(CursorSetProp("Buffering", 4))
            Check.Equal(2, (INT)OldVal("id"))
            DbAppend()
            Check.Equal(11u, Check.Throws<Error>((Action){ => SetFldState(1, 2) }):SubCode)
            Check.True(SetFldState(1, 4))
            Check.True(CursorSetProp("Buffering", 5))
            Check.Equal(-1, RecNo())
            Check.Equal(1545u, Check.ThrowsAny<Error>((Action){ => CursorSetProp("Buffering", mode) }):SubCode)
            Check.Equal(2, TableRevert(TRUE))
            Check.True(CursorSetProp("Buffering", 1))
            SET MULTILOCKS OFF
        }, FALSE)

    [Fact];
    METHOD BufferingErrorContext() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, CHECK id > 0 ERROR "too low")
            INSERT INTO edits VALUES (1)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            FieldPut(1, -1)
            CREATE CURSOR other (id I)
            LOCAL ARRAY rejected[1], errors[1]
            Check.False(TableUpdate(2, FALSE, "edits", "rejected"))
            Check.Equal(-1, (INT)rejected[1])
            Check.Equal(1, (INT)AError(errors))
            Check.Equal(1583, (INT)errors[1])
            Check.Equal("too low", (STRING)errors[2])
            Check.Equal("too low", (STRING)errors[3])
            Check.Equal((INT)Select("edits"), (INT)errors[4])
            Check.Equal(1, TableRevert(TRUE, "edits"))
        }, FALSE)


    [Fact];
    METHOD BufferingPendingChecks() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I CHECK id > 0, qty I CHECK qty > 0)
            INSERT INTO edits VALUES (1, 1)
            INSERT INTO edits VALUES (2, 2)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            Check.Equal(1582u, Check.ThrowsAny<Error>((Action){ => FieldPut(1, -1) }):SubCode)
            FieldPut(2, 4)
            Check.Equal(1582u, Check.ThrowsAny<Error>((Action){ => DbGoTo(1) }):SubCode)
            Check.Equal(1582u, Check.ThrowsAny<Error>((Action){ => FieldPut(2, -2) }):SubCode)
            FieldPut(1, 3)
            Check.False(TableUpdate())
            FieldPut(2, 5)
            Check.True(TableUpdate())
            Check.ThrowsAny<Error>((Action){ =>
                INSERT INTO edits VALUES (-1, 1)
            })
            Check.Equal(2, (INT)RecCount())
            DbAppend()
            FieldPut(1, 4)
            Check.Equal(1582u, Check.ThrowsAny<Error>((Action){ => DbGoTo(1) }):SubCode)
            Check.Equal(-1, RecNo())
            FieldPut(2, 7)
            GO TOP
            Check.True(TableUpdate(1))
            Check.Equal(3, (INT)RecCount())
        }, FALSE)


    [Fact];
    METHOD BufferingConditionalTag() AS VOID
        FIELD qty
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (1, 10)
            INSERT INTO edits VALUES (2, 20)
            INSERT INTO edits VALUES (3, 30)
            INDEX ON qty TAG idx FOR qty > 10
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            GO 1
            FieldPut(2, 25)
            GO 2
            FieldPut(2, 5)
            INSERT INTO edits VALUES (4, 15)
            VAR expected := <INT>{-1, 1, 3}
            VAR count := 0
            GO TOP
            SCAN
                count++
                Check.Equal(expected[count], RecNo())
            ENDSCAN
            Check.Equal(3, count)
            GO TOP
            LOCATE FOR qty = 25
            Check.True(Found())
            Check.Equal(1, RecNo())
            GO TOP
            LOCATE FOR qty = 15
            Check.True(Found())
            Check.Equal(-1, RecNo())
        }, FALSE)


    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingRelatedChild(reverting AS LOGIC) AS VOID
        FIELD id
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR kid (cid I, qty I)
            INSERT INTO kid VALUES (1, 100)
            INSERT INTO kid VALUES (2, 200)
            INDEX ON cid TAG kidx
            GO TOP
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            FieldPut(2, 111)
            CREATE CURSOR parentrows (id I)
            INSERT INTO parentrows VALUES (1)
            INSERT INTO parentrows VALUES (2)
            GO TOP
            SET RELATION TO id INTO kid
            Check.Equal(1, (INT)RecNo("kid"))
            GO 2
            IF reverting
                Check.Equal(0, TableRevert(FALSE, "kid"))
            ELSE
                Check.True(TableUpdate(0, TRUE, "kid"))
            ENDIF
            Check.Equal(2, RecNo("kid"))
            Check.Equal(1, (INT)GetNextModified(0, "kid"))
            Check.Equal(200, (INT)CurVal("qty", "kid"))
            SET RELATION TO
            DbSelectArea("kid")
            GO TOP
            Check.Equal(111, (INT)FieldGet(2))
        }, FALSE)

    [Fact];
    METHOD BufferingEmptyOrder() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (1)
            INSERT INTO edits VALUES (2)
            INDEX ON id TAG idx
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            GO TOP
            FieldPut(1, 3)
            Check.True(DbSeek(3))
            Check.False(IndexSeek(9, FALSE, "edits", "idx"))
            Check.False(Found())
            Check.Equal(1, RecNo())
            DbSetFilter({ => (INT)FieldGet(1) > 30 }, "id > 30")
            GO BOTTOM
            Check.True(Eof() .AND. Bof())
            Check.Equal(3, RecNo())
            Check.Equal(0, (INT)FieldGet(1))
            Check.Equal(0, TableRevert())
            Check.True(TableUpdate())
            DbClearFilter()
            Check.Equal(1, (INT)GetNextModified(0))
            Check.Equal(5u, Check.ThrowsAny<Error>((Action){ => DbGoTo(-3) }):SubCode)
        }, FALSE)


    [Theory, InlineData(3), InlineData(5)];
    METHOD BufferingOldValBaseline(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE TABLE edits FREE (id I, qty I, note M)
            INSERT INTO edits VALUES (1, 10, 'first')
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            DbCloseArea()
            DbUseArea(TRUE, "DBFVFP", path, "other", TRUE, FALSE)
            DbUseArea(TRUE, "DBFVFP", path, "edits", TRUE, FALSE)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            Check.Equal(2, (INT)OldVal("id+1"))
            Check.Equal("1111", (STRING)GetFldState(-1))
            DbSelectArea("other")
            Check.True(RLock())
            FieldPut(2, 20)
            FieldPut(3, "second")
            DbUnlock()
            DbSelectArea("edits")
            SKIP 0
            Check.Equal(20, (INT)CurVal("qty"))
            Check.Equal(10, (INT)OldVal("qty"))
            Check.Equal("first", (STRING)OldVal("note"))
            FieldPut(2, 99)
            Check.False(TableUpdate())
            Check.Equal(1585u, ((Error)RuntimeState.LastRddError):SubCode)
            Check.Equal(1, TableRevert())
            Check.Equal(20, (INT)OldVal("qty"))
            Check.Equal("second", (STRING)FieldGet(3))
        }, FALSE)

    [Theory, InlineData(2), InlineData(4)];
    METHOD BufferingExplicitUnlock(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE TABLE edits FREE (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            DbCloseArea()
            DbUseArea(TRUE, "DBFVFP", path, "edits", TRUE, FALSE)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            FieldPut(2, 77)
            DbUnlockAll()
            Check.Equal(IIF(mode == 2, 77, 11), (INT)CurVal("qty"))
            IF mode == 4
                Check.False(TableUpdate(0, TRUE))
                Check.Equal(1502u, ((Error)RuntimeState.LastRddError):SubCode)
                Check.True(RLock())
                Check.True(TableUpdate())
                Check.True((LOGIC)DbRecordInfo(DBRI_LOCKED))
            ENDIF
            Check.Equal("111", (STRING)GetFldState(-1))
        }, FALSE)


    [Fact];
    METHOD BufferingAutoIncrementLock() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE TABLE edits FREE (id I AUTOINC NEXTVALUE 10 STEP 3, qty I)
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            DbCloseArea()
            DbUseArea(TRUE, "DBFVFP", path, "edits", TRUE, FALSE)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            VAR tries := RuntimeState.LockTries
            TRY
                RuntimeState.LockTries := 1
                USING VAR probe := System.IO.FileStream{path, System.IO.FileMode.Open, System.IO.FileAccess.ReadWrite, System.IO.FileShare.ReadWrite}
                probe:Lock(2147483646, 1)
                USING VAR timer := System.Threading.Timer{{ state => probe:Dispose() }, NULL, 5000, -1}
                Check.False(RuntimeState.Workareas:CurrentWorkarea:Append(FALSE))
                Check.Equal(108u, ((Error)RuntimeState.LastRddError):SubCode)
                Check.Equal(0, (INT)RecCount())
            FINALLY
                RuntimeState.LockTries := tries
            END TRY
            DbAppend()
            Check.Equal(10, (INT)FieldGet(1))
            Check.True(TableUpdate())
        }, FALSE)


    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingResumeScan(descending AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (1, 10)
            INSERT INTO edits VALUES (2, 20)
            INSERT INTO edits VALUES (3, 30)
            INSERT INTO edits VALUES (4, 40)
            INSERT INTO edits VALUES (5, 50)
            IF descending
                INDEX ON qty TAG idx FOR id > 0 DESCENDING
            ELSE
                INDEX ON qty TAG idx FOR id > 0
            ENDIF
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            VAR count := 0
            GO TOP
            SCAN
                count++
                Check.Equal(IIF(descending, 6 - count, count), RecNo())
                IF RecNo() == 3
                    FieldPut(1, 0)
                ENDIF
            ENDSCAN
            Check.Equal(5, count)
            GO 3
            SKIP -1
            Check.Equal(IIF(descending, 4, 2), RecNo())
            GO 3
            SKIP 2
            Check.Equal(IIF(descending, 1, 5), RecNo())
        }, FALSE)


    [Theory, InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD BufferingRollbackPosition(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            INSERT INTO edits VALUES (2, 22)
            SET MULTILOCKS ON
            Check.True(MakeTransactable())
            Check.True(CursorSetProp("Buffering", mode))
            GO TOP
            BEGIN TRANSACTION
                FieldPut(2, 31)
                GO 2
                FieldPut(2, 32)
            ROLLBACK
            Check.Equal(2, RecNo())
            Check.Equal(22, (INT)FieldGet(2))
            FOR VAR submit := 0 TO 1
                GO TOP
                BEGIN TRANSACTION
                    DbAppend()
                    FieldPut(2, 42)
                    IF submit == 1
                        Check.True(TableUpdate())
                    ENDIF
                ROLLBACK
                Check.True(Eof())
                Check.Equal(3, RecNo())
                Check.Equal(2, (INT)RecCount())
            NEXT
        }, FALSE)

    [Theory, InlineData(4, FALSE), InlineData(4, TRUE), InlineData(5, FALSE), InlineData(5, TRUE)];
    METHOD BufferingRetiredAppend(mode AS INT, keepFirst AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (9)
            Check.True(CursorSetProp("Buffering", mode))
            IF keepFirst
                INSERT INTO edits VALUES (1)
            ENDIF
            INSERT INTO edits VALUES (2)
            VAR tail := IIF(keepFirst, -2, -1)
            Check.Equal(tail, RecNo())
            Check.Equal(1, TableRevert())
            INSERT INTO edits VALUES (3)
            Check.Equal(tail, RecNo())
            Check.Equal(-1, (INT)GetNextModified(0))
            // A second edit invalidates the image, but the ID is already visible.
            FieldPut(1, 4)
            Check.Equal(1, TableRevert())
            INSERT INTO edits VALUES (5)
            Check.Equal(tail - 1, RecNo())
            Check.Equal(tail - 1, (INT)GetNextModified(tail))
            Check.Equal(5u, Check.ThrowsAny<Error>((Action){ => DbGoTo(tail) }):SubCode)
            Check.Equal(-tail, TableRevert(TRUE))
            INSERT INTO edits VALUES (6)
            Check.Equal(-1, RecNo())
            Check.Equal(-1, (INT)GetNextModified(0))
            Check.Equal(1, TableRevert())
            Check.True(TableUpdate(1))
            INSERT INTO edits VALUES (7)
            Check.Equal(-1, RecNo())
        }, FALSE)

    [Theory, InlineData(4, FALSE), InlineData(4, TRUE), InlineData(5, FALSE), InlineData(5, TRUE)];
    METHOD BufferingRollbackValidatedEntry(mode AS INT, appended AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            INSERT INTO edits VALUES (2, 22)
            Check.True(MakeTransactable())
            Check.True(CursorSetProp("Buffering", mode))
            IF appended
                INSERT INTO edits VALUES (3, 17)
            ELSE
                GO 1
                FieldPut(2, 17)
            ENDIF
            VAR first := RecNo()
            Check.Equal(first, (INT)GetNextModified(0))
            BEGIN TRANSACTION
                GO 2
            ROLLBACK
            Check.Equal(2, RecNo())
            FieldPut(2, 25)
            DbGoTo(first)
            Check.Equal(17, (INT)FieldGet(2))
            FieldPut(2, 19)
            BEGIN TRANSACTION
                GO 2
            ROLLBACK
            Check.Equal(first, RecNo())
            Check.Equal(19, (INT)FieldGet(2))
            GO 2
            Check.Equal(25, (INT)FieldGet(2))
            Check.Equal(2, TableRevert(TRUE))
        }, FALSE)

    [Theory, InlineData(4, -1, FALSE), InlineData(5, -2, FALSE), InlineData(5, -1, TRUE)];
    METHOD BufferingSharedPartialRollback(mode AS INT, submitted AS INT, reposition AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE pending FREE (id I, qty I)
            INSERT INTO pending VALUES (1, 10)
            USE
            USE pending SHARED ALIAS edits
            USE pending AGAIN IN 0 SHARED ALIAS writer
            Check.True(MakeTransactable())
            Check.True(CursorSetProp("Buffering", mode))
            INSERT INTO edits VALUES (2, 20)
            INSERT INTO edits VALUES (3, 30)
            DbGoTo(submitted)
            Check.Equal(-1, (INT)GetNextModified(0))
            DbSelectArea("writer")
            APPEND BLANK
            REPLACE id WITH 4, qty WITH 40
            UNLOCK
            DbSelectArea("edits")
            VAR expected := IIF(reposition, -2, -1)
            BEGIN TRANSACTION
                BEGIN TRANSACTION
                    Check.True(TableUpdate(0))
                    IF reposition
                        DbGoTo(-2)
                    ENDIF
                ROLLBACK
                Check.Equal(expected, RecNo())
                Check.Equal(1 - expected, (INT)FieldGet(1))
            ROLLBACK
            Check.Equal(expected, RecNo())
            REPLACE qty WITH 55
            Check.True(TableUpdate(1))
            USE IN writer
            USE
            USE pending EXCLUSIVE
            Check.Equal(4, (INT)RecCount())
            GO 2
            Check.Equal(40, (INT)FieldGet(2))
            GO 3
            Check.Equal(2, (INT)FieldGet(1))
            Check.Equal(IIF(reposition, 20, 55), (INT)FieldGet(2))
            GO 4
            Check.Equal(3, (INT)FieldGet(1))
            Check.Equal(IIF(reposition, 55, 30), (INT)FieldGet(2))
        }, FALSE)

    [Theory, InlineData(4, FALSE), InlineData(5, TRUE)];
    METHOD BufferingRollbackReusedAppendId(mode AS INT, nested AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE pending FREE (id I, qty I)
            INSERT INTO pending VALUES (1, 10)
            Check.True(MakeTransactable())
            Check.True(CursorSetProp("Buffering", mode))
            INSERT INTO pending VALUES (2, 20)
            Check.Equal(-1, (INT)GetNextModified(0))
            BEGIN TRANSACTION
                IF nested
                    BEGIN TRANSACTION
                ENDIF
                Check.True(TableUpdate(1))
                INSERT INTO pending VALUES (3, 30)
                Check.Equal(-1, RecNo())
                IF nested
                    ROLLBACK
                    Check.True(Eof())
                ENDIF
            ROLLBACK
            // The new -1 disappeared. The original -1 is a different record.
            Check.True(Eof())
            Check.Equal(3, RecNo())
            Check.Equal(-1, (INT)GetNextModified(0))
            REPLACE qty WITH 55
            Check.True(TableUpdate(1))
            USE
            USE pending EXCLUSIVE
            Check.Equal(2, (INT)RecCount())
            GO 2
            Check.Equal(2, (INT)FieldGet(1))
            Check.Equal(20, (INT)FieldGet(2))
        }, FALSE)

    [Fact];
    METHOD BufferingRollbackDirtyEntry() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (1)
            INSERT INTO edits VALUES (2)
            SET MULTILOCKS ON
            Check.True(MakeTransactable())
            Check.True(CursorSetProp("Buffering", 5))
            GO TOP
            FieldPut(1, 10)
            BEGIN TRANSACTION
                GO 2
            ROLLBACK
            Check.Equal(1, RecNo())
            Check.Equal(10, (INT)FieldGet(1))
            DbAppend()
            FieldPut(1, 30)
            BEGIN TRANSACTION
                GO TOP
                Check.True(TableUpdate(1))
            ROLLBACK
            Check.Equal(-1, RecNo())
            Check.Equal(30, (INT)FieldGet(1))
        }, FALSE)

    [Theory, InlineData(4), InlineData(5)];
    METHOD BufferingCandidateTransfer(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I UNIQUE)
            INSERT INTO edits VALUES (1)
            INSERT INTO edits VALUES (2)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            GO 1
            FieldPut(1, 3)
            GO 2
            FieldPut(1, 1)
            GO 1
            GO 2
            Check.False(TableUpdate())
            Check.True(TableUpdate(1))
            GO 1
            Check.Equal(3, (INT)FieldGet(1))
            FieldPut(1, 4)
            GO 2
            FieldPut(1, 4)
            Check.Equal(1884u, Check.ThrowsAny<Error>((Action){ => DbGoTo(1) }):SubCode)
            Check.Equal(2, TableRevert(TRUE))
        }, FALSE)

    [Fact];
    METHOD BufferingCrossFieldCheck() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I CHECK qty <= ceilingval ERROR "too much", ceilingval I)
            INSERT INTO edits VALUES (1, 0, 10)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            FieldPut(3, 25)
            FieldPut(2, 20)
            Check.True(TableUpdate())
            Check.Equal(20, (INT)CurVal("qty"))
            Check.Equal(25, (INT)CurVal("ceilingval"))
        }, FALSE)

    [Fact];
    METHOD BufferingModifiedAgain() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, CHECK id > 0)
            INSERT INTO edits VALUES (1)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            FieldPut(1, 2)
            Check.Equal(0, (INT)GetNextModified(0, "edits", TRUE))
            Check.Equal(1, (INT)GetNextModified(0))
            FieldPut(1, -1)
            Check.Equal(1, (INT)GetNextModified(0, "edits", TRUE))
            Check.Equal(1583u, Check.ThrowsAny<Error>((Action){ => GetNextModified(0) }):SubCode)
            Check.Equal(1, TableRevert())
            SKIP
            Check.True(Eof())
            Check.True(SetFldState(1, 2))
            Check.True(SetFldState(0, 1))
            Check.Equal(11u, Check.ThrowsAny<Error>((Action){ => SetFldState(2, 2) }):SubCode)
            Check.True(IsNull(GetFldState(1)))
            Check.Equal(0, (INT)GetNextModified(0))
        }, FALSE)

    [Fact];
    METHOD BufferingAppendMemoRule() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I CHECK id <= LEN(notes), notes M)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            DbAppend()
            FieldPut(2, "text")
            FieldPut(1, 4)
            Check.True(TableUpdate())
            Check.Equal("text", (STRING)FieldGet(2))
        }, FALSE)

    [Fact];
    METHOD BufferingRetainedError() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I CHECK id > 0 ERROR "too low")
            INSERT INTO edits VALUES (1)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            LOCAL ARRAY errors[1]
            Check.Equal(1582u, Check.ThrowsAny<Error>((Action){ => FieldPut(1, 0) }):SubCode)
            Check.Equal(0, (INT)FieldGet(1))
            Check.Equal(1, TableRevert())
            Check.Equal(1, (INT)AError(errors))
            Check.Equal(1582, (INT)errors[1])
            Check.Equal("too low", (STRING)errors[2])
            Check.Equal("too low", (STRING)errors[3])
            Check.Equal((INT)Select("edits"), (INT)errors[4])
            VAR session := RuntimeState.DataSession
            VAR secondSession := DataSession{"buffer diagnostics"}
            TRY
                RuntimeState.SetDataSession(secondSession)
                Check.Equal(0, (INT)AError(errors))
            FINALLY
                RuntimeState.SetDataSession(session)
                DataSession.Close(secondSession)
            END TRY
            Check.Equal(1, (INT)AError(errors))
            Check.Equal(1582, (INT)errors[1])
        }, FALSE)

    [Fact];
    METHOD BufferingArgumentErrors() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (1)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            Check.Equal(1229u, Check.ThrowsAny<Error>((Action){ => GetNextModified() }):SubCode)
            Check.Equal(11u, Check.ThrowsAny<Error>((Action){ => GetNextModified(0, "edits", 1) }):SubCode)
            Check.Equal(17u, Check.ThrowsAny<Error>((Action){ => TableRevert(FALSE, 0) }):SubCode)
            Check.Equal(17u, Check.ThrowsAny<Error>((Action){ => GetFldState(1, TRUE) }):SubCode)
            Check.Equal(152u, Check.ThrowsAny<Error>((Action){ => OldVal("") }):SubCode)
            Check.Equal(1229u, Check.ThrowsAny<Error>((Action){ => SetFldState(1) }):SubCode)
            Check.True(CursorSetProp("Buffering", 5.5))
            Check.Equal(5, (INT)CursorGetProp("Buffering"))
            Check.Equal(13u, Check.ThrowsAny<Error>((Action){ => CurVal("id", 999) }):SubCode)
            Check.Equal(12u, Check.ThrowsAny<Error>((Action){ => OldVal("badfield") }):SubCode)
            Check.Equal(11u, Check.ThrowsAny<Error>((Action){ => OldVal(1) }):SubCode)
            Check.Equal(11u, Check.ThrowsAny<Error>((Action){ => GetFldState("badfield") }):SubCode)
            Check.Equal(11u, Check.ThrowsAny<Error>((Action){ => SetFldState(2, 2) }):SubCode)
            Check.Equal(1469u, Check.ThrowsAny<Error>((Action){ => CursorSetProp("Buffering", 6, 0) }):SubCode)
            Check.Equal(232u, Check.ThrowsAny<Error>((Action){ => TableUpdate(2, FALSE, "edits", "missing") }):SubCode)
            FieldPut(1, 7)
            PRIVATE scalarName := 3
            CREATE CURSOR activearea (id I)
            Check.Equal(232u, Check.ThrowsAny<Error>((Action){ => TableUpdate(0, FALSE, "edits", "scalarName") }):SubCode)
            Check.Equal(232u, Check.ThrowsAny<Error>((Action){ => TableUpdate(2, FALSE, "edits", "") }):SubCode)
            Check.Equal(11u, Check.ThrowsAny<Error>((Action){ => TableUpdate(2, FALSE, "edits", 1) }):SubCode)
            Check.Equal(11u, Check.ThrowsAny<Error>((Action){ => TableUpdate(3, FALSE, "edits") }):SubCode)
            Check.Equal(11u, Check.ThrowsAny<Error>((Action){ => TableRevert(1, "edits") }):SubCode)
            Check.Equal(1, (INT)CurVal("id", "edits"))
            Check.Equal(1, (INT)GetNextModified(0, "edits"))
            Check.Equal((INT)Select("activearea"), (INT)Select())
            LOCAL ARRAY rejected[2,2]
            rejected[1] := 42
            Check.Equal(11u, Check.ThrowsAny<Error>((Action){ => TableUpdate(2, FALSE, "edits", rejected[1]) }):SubCode)
            Check.Equal(1, (INT)GetNextModified(0, "edits"))
            Check.True(TableUpdate(TRUE, FALSE, "edits", "rejected"))
            Check.Equal(-1, (INT)rejected[1])
            Check.Equal(1, (INT)ALen(rejected, 2))
            Check.Equal(7, (INT)CurVal("id", "edits"))
        }, FALSE)

    [Theory];
    [InlineData(3)];
    [InlineData(5)];
    METHOD BufferingMemoAssignment(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, notes M NOT NULL, remarks M NULL)
            INSERT INTO edits VALUES (1, "keep", "done")
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            Check.Equal(9u, Check.ThrowsAny<Error>((Action){ => FieldPut(2, 123) }):SubCode)
            Check.Equal(1581u, Check.ThrowsAny<Error>((Action){ => FieldPut(2, DBNull.Value) }):SubCode)
            Check.Equal("1111", (STRING)GetFldState(-1))
            Check.Equal("keep", (STRING)FieldGet(2))
            FieldPut(3, DBNull.Value)
            Check.True(IsNull(FieldGet(3)))
            Check.Equal("1112", (STRING)GetFldState(-1))
            Check.True(TableUpdate())
            Check.True(IsNull(FieldGet(3)))
            DbAppend()
            Check.Equal(9u, Check.ThrowsAny<Error>((Action){ => FieldPut(2, FALSE) }):SubCode)
            Check.Equal("3333", (STRING)GetFldState(-1))
            Check.Equal(1, TableRevert())
        }, FALSE)

    [Fact];
    METHOD BufferingAcceptedFieldRules() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (qty I CHECK qty <= ceilingval ERROR "too much", ceilingval I)
            INSERT INTO edits VALUES (0, 10)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            FieldPut(1, 9)
            FieldPut(2, 5)
            Check.True(TableUpdate())
            Check.Equal(9, (INT)CurVal("qty"))
            DbAppend()
            FieldPut(2, 20)
            FieldPut(1, 12)
            FieldPut(2, 10)
            Check.True(TableUpdate())
            Check.Equal(12, (INT)CurVal("qty"))
            Check.Equal(1582u, Check.ThrowsAny<Error>((Action){ => FieldPut(1, 30) }):SubCode)
            Check.False(TableUpdate())
            FieldPut(2, 35)
            Check.Equal(2, (INT)GetNextModified(0))
            FieldPut(2, 20)
            Check.True(TableUpdate())
        }, FALSE)

    [Fact];
    METHOD BufferingAllFieldStates() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (1, 10)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            Check.True(SetFldState("qty", 1))
            Check.Equal("111", (STRING)GetFldState(-1))
            Check.Equal(0, (INT)GetNextModified(0, "edits", TRUE))
            Check.Equal(1, (INT)GetNextModified(0))
            Check.Equal(1, TableRevert())
            Check.True(SetFldState(-1, 2))
            Check.Equal("222", (STRING)GetFldState(-1))
            Check.False(Deleted())
            Check.Equal(1, (INT)GetNextModified(0))
            Check.True(SetFldState(-1, 1))
            Check.Equal("111", (STRING)GetFldState(-1))
            Check.Equal(1, (INT)GetNextModified(0, "edits", TRUE))
            Check.Equal(11u, Check.ThrowsAny<Error>((Action){ => SetFldState(-1, 3) }):SubCode)
            Check.True(TableUpdate())
            DbAppend()
            Check.True(SetFldState(-1, 4))
            Check.Equal("444", (STRING)GetFldState(-1))
            Check.False(Deleted())
            Check.True(SetFldState(-1, 3))
            Check.Equal("333", (STRING)GetFldState(-1))
            Check.Equal(11u, Check.ThrowsAny<Error>((Action){ => SetFldState(-1, 1) }):SubCode)
            Check.Equal(-1, (INT)GetNextModified(0))
            Check.Equal(1, TableRevert())
        }, FALSE)

    [Fact];
    METHOD BufferingAppendEnumeration() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (1)
            INSERT INTO edits VALUES (2)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            FOR VAR id := 3 TO 5
                DbAppend()
                FieldPut(1, id)
            NEXT
            Check.Equal(-1, (INT)GetNextModified(2))
            Check.Equal(-2, (INT)GetNextModified(3))
            Check.Equal(-3, (INT)GetNextModified(4))
            Check.Equal(0, (INT)GetNextModified(5))
            DbGoTo(-2)
            Check.Equal(1, TableRevert())
            Check.Equal(-3, (INT)GetNextModified(3))
            Check.Equal(-3, (INT)GetNextModified(-1))
            Check.Equal(-3, (INT)GetNextModified(-2))
            Check.Equal(0, (INT)GetNextModified(4))
            Check.Equal(0, (INT)GetNextModified(-3))
        }, FALSE)

    [Fact];
    METHOD BufferingRollbackValidation() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (1, 10)
            INSERT INTO edits VALUES (2, 20)
            INDEX ON qty TAG qty
            SET MULTILOCKS ON
            Check.True(MakeTransactable())
            Check.True(CursorSetProp("Buffering", 5))
            GO TOP
            FieldPut(2, 17)
            BEGIN TRANSACTION
                BEGIN TRANSACTION
                    GO 2
                    Check.Equal(1, (INT)GetNextModified(0, "edits", TRUE))
                ROLLBACK
                Check.Equal(1, RecNo())
                Check.Equal(0, (INT)GetNextModified(0, "edits", TRUE))
                GO 2
            ROLLBACK
            Check.Equal(0, (INT)GetNextModified(0, "edits", TRUE))
            Check.Equal(1, RecNo())
            Check.Equal(17, (INT)FieldGet(2))
            Check.Equal("112", (STRING)GetFldState(-1))
            Check.Equal(1, (INT)GetNextModified(0))
            FieldPut(2, 19)
            Check.True(IndexSeek(17, FALSE))
            BEGIN TRANSACTION
                GO 2
                Check.True(IndexSeek(19, FALSE))
            ROLLBACK
            Check.Equal(19, (INT)FieldGet(2))
            Check.True(IndexSeek(17, FALSE))
            Check.False(IndexSeek(19, FALSE))
            Check.Equal(1, (INT)GetNextModified(0, "edits", TRUE))
        }, FALSE)
    [Theory, InlineData(1), InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD BufferingDependentDefaults(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I DEFAULT 5, qty I DEFAULT id + 2, price I DEFAULT qty + 1)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            DbAppend()
            Check.Equal(7, (INT)FieldGet(2))
            Check.Equal(8, (INT)FieldGet(3))
            REPLACE id WITH 20, qty WITH 50
            DbAppend()
            Check.Equal(5, (INT)FieldGet(1))
            Check.Equal(7, (INT)FieldGet(2))
            Check.Equal(8, (INT)FieldGet(3))
            INSERT INTO edits (id) VALUES (19)
            Check.Equal(21, (INT)FieldGet(2))
            IF mode > 1
                Check.True(TableUpdate(TRUE))
            ENDIF
            GO 3
            Check.Equal(22, (INT)FieldGet(3))
            CREATE CURSOR future (id I DEFAULT qty + 2, qty I DEFAULT 5, price I DEFAULT id + qty)
            Check.True(CursorSetProp("Buffering", mode))
            INSERT INTO future (qty) VALUES (19)
            Check.Equal(2, (INT)FieldGet(1))
            Check.Equal(21, (INT)FieldGet(3))
        }, FALSE)

    [Theory, InlineData(1), InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD BufferingRejectedAssignments(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I NOT NULL, qty I NOT NULL, title C(5) NOT NULL, notes M NOT NULL)
            INSERT INTO edits VALUES (1, 10, "start", "abc")
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            FOR VAR pos := 1 TO 4
                Check.Equal(1581u, Check.ThrowsAny<Error>((Action){ => FieldPut(pos, DBNull.Value) }):SubCode)
            NEXT
            Check.Equal(10, (INT)FieldGet(2))
            IF mode > 1
                Check.Equal("11111", (STRING)GetFldState(-1))
            ENDIF
            Check.Equal(9u, Check.ThrowsAny<Error>((Action){ =>
                REPLACE qty WITH 17, title WITH 123
            }):SubCode)
            Check.Equal(17, (INT)FieldGet(2))
            Check.Equal("start", (STRING)FieldGet(3))
            Check.Equal(9u, Check.ThrowsAny<Error>((Action){ =>
                REPLACE qty WITH 25, notes WITH 123
            }):SubCode)
            Check.Equal(25, (INT)FieldGet(2))
            Check.Equal("abc", (STRING)FieldGet(4))
            IF mode > 1
                Check.Equal("11211", (STRING)GetFldState(-1))
                Check.Equal(1, TableRevert(TRUE))
                Check.Equal(10, (INT)FieldGet(2))
            ENDIF
        }, FALSE)

    [Theory, InlineData(3), InlineData(5)];
    METHOD BufferingDeletedRules(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I UNIQUE, qty I CHECK qty > 0 ERROR "low", CHECK id > 0 ERROR "bad")
            INSERT INTO edits VALUES (1, 10)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            FieldPut(1, -1)
            DbDelete()
            Check.True(TableUpdate())
            Check.True(Deleted())
            DbRecall()
            Check.False(TableUpdate())
            Check.Equal(1, TableRevert())
            DbAppend()
            DbDelete()
            Check.True(TableUpdate())
            FieldPut(2, -1)
            Check.True(TableUpdate())
            DbRecall()
            FieldPut(1, 2)
            Check.False(TableUpdate())
            Check.Equal(1582u, ((Error)RuntimeState.LastRddError):SubCode)
            FieldPut(2, 1)
            Check.True(TableUpdate())
            DbAppend()
            FieldPut(1, 2)
            DbDelete()
            Check.False(TableUpdate())
            Check.Equal(1884u, ((Error)RuntimeState.LastRddError):SubCode)
            Check.Equal(1, TableRevert())
        }, FALSE)

    [Theory, InlineData(1), InlineData(3), InlineData(5)];
    METHOD BufferingDefaultImages(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE CURSOR edits (notes M DEFAULT "read", qty I DEFAULT Len(notes), id I NULL DEFAULT .NULL., opt I DEFAULT Nvl(id, 6))
            Check.True(CursorSetProp("Buffering", mode))
            Check.True(DbAppend())
            Check.Equal(4, (INT)FieldGet(2))
            Check.True(IsNull(FieldGet(3)))
            Check.Equal(6, (INT)FieldGet(4))
            IF mode > 1
                Check.True(TableUpdate())
            ENDIF
            CREATE CURSOR invalidrow (id I NOT NULL DEFAULT .NULL., qty I DEFAULT id + 2)
            Check.True(CursorSetProp("Buffering", mode))
            Check.False(DbAppend())
            Check.Equal(1581u, ((Error)RuntimeState.LastRddError):SubCode)
            Check.Equal(0, (INT)RecCount())
            INSERT INTO invalidrow (id) VALUES (10)
            Check.Equal(12, (INT)FieldGet(2))
        }, FALSE)

    [Theory, InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD BufferingReset(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (1)
            SET MULTILOCKS ON
            VAR previous := (INT)CursorGetProp("Buffering", 0)
            TRY
                Check.True(CursorSetProp("Buffering", 3, 0))
                Check.True(CursorSetProp("Buffering", mode))
                FieldPut(1, 2)
                Check.Equal(11u, Check.ThrowsAny<Error>((Action){ => CursorSetProp("Buffering", , "edits") }):SubCode)
                Check.Equal(1469u, Check.ThrowsAny<Error>((Action){ => CursorSetProp("Buffering", FALSE) }):SubCode)
                IF mode > 3
                    Check.Equal(1545u, Check.ThrowsAny<Error>((Action){ => CursorSetProp("Buffering") }):SubCode)
                    Check.Equal(1, TableRevert())
                ENDIF
                Check.True(CursorSetProp("Buffering"))
                Check.Equal(1, (INT)CursorGetProp("Buffering"))
                Check.Equal(IIF(mode < 4, 2, 1), (INT)FieldGet(1))
                Check.Equal(3, (INT)CursorGetProp("Buffering", 0))
                Check.True(CursorSetProp("Buffering", mode))
                Check.True(CursorSetProp("Buffering", DBNull.Value))
                Check.Equal(1, (INT)CursorGetProp("Buffering"))
                Check.True(CursorSetProp("Buffering", TRUE))
                Check.True(CursorSetProp("Buffering", DBNull.Value, 0))
                Check.Equal(1, (INT)CursorGetProp("Buffering", 0))
            FINALLY
                CursorSetProp("Buffering", previous, 0)
            END TRY
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingLocalProperties(cursor AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            IF cursor
                CREATE CURSOR edits (id I, qty I)
            ELSE
                CREATE TABLE edits FREE (id I, qty I)
            ENDIF
            CREATE CURSOR caller (id I)
            FOREACH VAR name IN <STRING>{"CompareMemo", "WhereType", "SendUpdates", "BatchUpdateCount", "UpdatableFieldList", "SQL", "Tables"}
                Check.Equal(1468u, Check.ThrowsAny<Error>((Action){ => CursorGetProp(name, "edits") }):SubCode)
                Check.Equal(1468u, Check.ThrowsAny<Error>((Action){ => CursorSetProp(name, 1, "edits") }):SubCode)
            NEXT
            Check.True((LOGIC)CursorGetProp("CompareMemo", 0))
            Check.Equal(1473u, Check.ThrowsAny<Error>((Action){ => CursorSetProp("KeyFieldList", "id", 0) }):SubCode)
            Check.Equal(1473u, Check.ThrowsAny<Error>((Action){ => CursorGetProp("SendUpdates", 0) }):SubCode)
            Check.Equal(1470u, Check.ThrowsAny<Error>((Action){ => CursorGetProp("missing", "edits") }):SubCode)
            Check.Equal(1467u, Check.ThrowsAny<Error>((Action){ => CursorSetProp("ConnectName", "x", "edits") }):SubCode)
            Check.Equal(1533u, Check.ThrowsAny<Error>((Action){ => CursorSetProp("Database", "x", "edits") }):SubCode)
            Check.Equal("", (STRING)CursorGetProp("KeyFieldList", "edits"))
            Check.True(CursorSetProp("KeyFieldList", "qty, ID,qty", "edits"))
            Check.Equal("id,qty", (STRING)CursorGetProp("KeyFieldList", "edits"))
            Check.Equal(1479u, Check.ThrowsAny<Error>((Action){ => CursorSetProp("KeyFieldList", "oops", "edits") }):SubCode)
            Check.Equal("id,qty", (STRING)CursorGetProp("KeyFieldList", "edits"))
            Check.Equal("", (STRING)CursorGetProp("KeyFieldList"))
            Check.True(CursorSetProp("KeyFieldList", DBNull.Value, "edits"))
            Check.Equal("", (STRING)CursorGetProp("KeyFieldList", "edits"))
            Check.True((LOGIC)CursorGetProp("AutoIncError"))
            Check.True(CursorSetProp("AutoIncError", 0))
            Check.False((LOGIC)CursorGetProp("AutoIncError"))
            Check.True(CursorSetProp("Refresh", 3600))
            Check.Equal(3600, (INT)CursorGetProp("Refresh"))
            Check.Equal(1469u, Check.ThrowsAny<Error>((Action){ => CursorSetProp("Refresh", 3601) }):SubCode)
            Check.True(CursorSetProp("Refresh"))
            Check.Equal(-2, (INT)CursorGetProp("Refresh"))
            Check.Equal("CALLER", Alias())
        }, FALSE)

    [Theory, InlineData(3), InlineData(5)];
    METHOD BufferingMissingOriginal(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            FOR VAR stepNo := 1 TO 3
                IF stepNo == 2
                    DbAppend()
                ELSEIF stepNo == 3
                    Check.True(TableUpdate())
                    SKIP
                ENDIF
                VAR before := RecNo()
                Check.True(IsNull(OldVal("id")))
                Check.True(IsNull(CurVal("qty + 2")))
                Check.True(IsNull(OldVal("edits.id")))
                Check.Equal(12u, Check.ThrowsAny<Error>((Action){ => CurVal("unknownfield") }):SubCode)
                Check.Equal(12u, Check.ThrowsAny<Error>((Action){ => OldVal("unknownfield + 1") }):SubCode)
                Check.Equal(before, RecNo())
            NEXT
        }, FALSE)

    [Theory, InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD BufferingMaintenance(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE TABLE edits FREE (id I, qty I)
            INSERT INTO edits VALUES (1, 10)
            INSERT INTO edits VALUES (2, 20)
            DbDelete()
            INDEX ON id TAG idx
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            Check.True(DbReindex())
            GO TOP
            IF mode >= 4
                FOR VAR pass := 1 TO 2
                    Check.Equal(1579u, Check.ThrowsAny<Error>((Action){ => DbPack() }):SubCode)
                    Check.Equal(1579u, Check.ThrowsAny<Error>((Action){ => DbZap() }):SubCode)
                    Check.Equal(1579u, Check.ThrowsAny<Error>((Action){ =>
                        INDEX ON qty TAG xqty
                    }):SubCode)
                    IF pass == 1
                        FieldPut(2, 11)
                    ENDIF
                NEXT
                Check.Equal(1579u, Check.ThrowsAny<Error>((Action){ => DbReindex() }):SubCode)
                Check.Equal(2, (INT)RecCount())
                Check.True(OrdDestroy("idx"))
                Check.Equal(11, (INT)FieldGet(2))
                Check.Equal(1, TableRevert())
                Check.Equal(10, (INT)FieldGet(2))
                Check.True(DbReindex())
            ELSE
                FieldPut(2, 11)
                Check.True(DbPack())
                Check.Equal(1, (INT)RecCount())
                Check.Equal(11, (INT)CurVal("qty"))
                FieldPut(2, 12)
                INDEX ON qty TAG xqty
                Check.Equal(12, (INT)CurVal("qty"))
                FieldPut(2, 13)
                Check.True(DbReindex())
                Check.Equal(13, (INT)CurVal("qty"))
                FieldPut(2, 14)
                Check.True(OrdDestroy("xqty"))
                Check.Equal(13, (INT)CurVal("qty"))
                Check.Equal(14, (INT)FieldGet(2))
                Check.True(DbZap())
                Check.Equal(0, (INT)RecCount())
            ENDIF
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            DbCloseArea()
            DbUseArea(TRUE, "DBFVFP", path, "reopened", FALSE, FALSE)
            Check.Equal(IIF(mode >= 4, 2, 0), (INT)RecCount())
        }, FALSE)

    [Theory, InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD BufferingMaintenanceErrors(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, CHECK id > 0)
            INSERT INTO edits VALUES (1)
            INDEX ON id TAG idx
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            FieldPut(1, -1)
            Check.Equal((DWORD)IIF(mode >= 4, 1579, 1115), Check.ThrowsAny<Error>((Action){ => DbPack() }):SubCode)
            VAR expected := (DWORD)IIF(mode >= 4, 1579, 1583)
            Check.Equal(expected, Check.ThrowsAny<Error>((Action){ => DbZap() }):SubCode)
            Check.Equal(expected, Check.ThrowsAny<Error>((Action){ =>
                INDEX ON id TAG other
            }):SubCode)
            Check.Equal(1583u, Check.ThrowsAny<Error>((Action){ => DbReindex() }):SubCode)
            Check.True(OrdDestroy("idx"))
            Check.Equal(-1, (INT)FieldGet(1))
            Check.Equal(1, TableRevert())
            Check.Equal(1, (INT)FieldGet(1))
        }, FALSE)

    PRIVATE STATIC METHOD OpenImagePair(mode AS INT) AS VOID
        CREATE TABLE edits FREE (id I, qty I, note M)
        INSERT INTO edits VALUES (1, 10, "first")
        VAR path := (STRING)DbInfo(DBI_FULLPATH)
        DbCloseArea()
        DbUseArea(TRUE, "DBFVFP", path, "writer", TRUE, FALSE)
        DbUseArea(TRUE, "DBFVFP", path, "edits", TRUE, FALSE)
        SET MULTILOCKS ON
        Check.True(MakeTransactable())
        Check.True(CursorSetProp("Buffering", mode))
        RETURN

    [Theory, InlineData(2, 0), InlineData(2, 1), InlineData(3, 0), InlineData(3, 1), InlineData(3, 2), ;
        InlineData(4, 0), InlineData(4, 1), InlineData(5, 0), InlineData(5, 1), InlineData(5, 2)];
    METHOD BufferingCleanSnapshot(mode AS INT, action AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenImagePair(mode)
            Check.Equal(10, (INT)OldVal("qty"))
            DbSelectArea("writer")
            REPLACE qty WITH 99, note WITH "other"
            DbCommit()
            DbSelectArea("edits")
            DO CASE
            CASE action == 0
                Check.True(TableUpdate(1))
            CASE action == 1
                BEGIN TRANSACTION
                    BEGIN TRANSACTION
                    END TRANSACTION
                    Check.Equal(10, (INT)OldVal("qty"))
                END TRANSACTION
            OTHERWISE
                BEGIN TRANSACTION
                ROLLBACK
            ENDCASE
            VAR pinned := mode < 4 .AND. action != 2
            Check.Equal(IIF(pinned, 10, 99), (INT)OldVal("qty"))
            Check.Equal(IIF(pinned, "first", "other"), (STRING)OldVal("note"))
            IF mode == 3 .OR. mode == 5
                Check.Equal(99, (INT)CurVal("qty"))
                REPLACE qty WITH 12
                Check.Equal(!pinned, TableUpdate())
                IF pinned
                    Check.Equal(1585u, ((Error)RuntimeState.LastRddError):SubCode)
                    Check.Equal(1, TableRevert())
                ENDIF
                GO 1
                Check.Equal(IIF(pinned, 99, 12), (INT)FieldGet(2))
            ENDIF
        }, FALSE)

    [Theory, InlineData(1), InlineData(2), InlineData(3), InlineData(4), InlineData(5)];
    METHOD BufferingRollbackOnlyAppend(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE CURSOR edits (id I)
            Check.True(MakeTransactable())
            Check.True(CursorSetProp("Buffering", mode))
            BEGIN TRANSACTION
            ROLLBACK
            Check.True(Bof())
            FOR VAR submit := 0 TO 1
                BEGIN TRANSACTION
                    APPEND BLANK
                    REPLACE id WITH 5
                    IF submit == 1 .AND. mode > 1
                        Check.True(TableUpdate(1))
                    ENDIF
                ROLLBACK
                Check.Equal(0, (INT)RecCount())
                Check.Equal(1, RecNo())
                Check.True(Eof())
                Check.False(Bof())
                GO TOP
                Check.True(Bof())
            NEXT
        }, FALSE)

    [Theory, InlineData(2, FALSE), InlineData(2, TRUE), InlineData(3, FALSE), ;
        InlineData(4, FALSE), InlineData(4, TRUE), InlineData(5, FALSE)];
    METHOD BufferingStoredImage(mode AS INT, readFirst AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenImagePair(mode)
            Check.True(RLock("1", "writer"))
            IF readFirst
                Check.Equal(10, (INT)CurVal("qty"))
            ENDIF
            FieldPut(2, 15)
            VAR optimistic := mode == 3 .OR. mode == 5
            FOR VAR change := 1 TO 2
                DbSelectArea("writer")
                VAR qty := IIF(change == 1, 22, 33)
                VAR note := IIF(change == 1, "second", "third")
                FieldPut(2, qty)
                FieldPut(3, note)
                DbCommit()
                DbSelectArea("edits")
                Check.Equal(15, (INT)FieldGet(2))
                Check.Equal(IIF(optimistic .OR. readFirst, 10, 22), (INT)OldVal("qty"))
                Check.Equal(IIF(optimistic, qty, IIF(readFirst, 10, 22)), (INT)CurVal("qty + 0"))
                Check.Equal(IIF(optimistic .OR. readFirst, "first", "second"), (STRING)OldVal("note"))
                Check.Equal(IIF(optimistic, note, IIF(readFirst, "first", "second")), (STRING)CurVal("note"))
                IF mode >= 4
                    GO TOP
                ENDIF
            NEXT
            Check.Equal(!optimistic, TableUpdate())
            IF optimistic
                Check.Equal(1585u, ((Error)RuntimeState.LastRddError):SubCode)
                Check.Equal(1, TableRevert())
            ENDIF
            Check.Equal(IIF(optimistic, 33, 15), (INT)CurVal("qty"))
            Check.Equal(IIF(optimistic, "third", "first"), (STRING)OldVal("note"))
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingRelock(replaceAgain AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenImagePair(4)
            Check.Equal(10, (INT)OldVal("qty"))
            IF !replaceAgain
                Check.True(RLock())
            ENDIF
            FieldPut(2, 15)
            DbUnlock()
            DbSelectArea("writer")
            Check.True(RLock())
            FieldPut(1, 2)
            FieldPut(2, 22)
            DbUnlock()
            DbSelectArea("edits")
            Check.Equal(22, (INT)CurVal("qty"))
            Check.False(TableUpdate(0, TRUE))
            Check.Equal(1502u, ((Error)RuntimeState.LastRddError):SubCode)
            IF replaceAgain
                FieldPut(2, 16)
            ELSE
                Check.True(RLock())
            ENDIF
            Check.True(TableUpdate())
            Check.Equal(1, (INT)CurVal("id"))
            Check.Equal(IIF(replaceAgain, 16, 15), (INT)OldVal("qty"))
            Check.Equal(!replaceAgain, IsRLocked())
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingStoredImageBoundary(transaction AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenImagePair(4)
            Check.True(RLock("1", "writer"))
            FieldPut(2, 15)
            DbSelectArea("writer")
            FieldPut(2, 22)
            DbCommit()
            DbSelectArea("edits")
            IF transaction
                BEGIN TRANSACTION
            ELSE
                Check.Equal(1, (INT)GetNextModified(0))
            ENDIF
            DbSelectArea("writer")
            FieldPut(2, 33)
            DbCommit()
            DbSelectArea("edits")
            Check.Equal(22, (INT)CurVal("qty"))
            IF transaction
                ROLLBACK
            ENDIF
            Check.Equal(22, (INT)OldVal("qty"))
            Check.Equal(15, (INT)FieldGet(2))
            Check.Equal(1, TableRevert())
            Check.Equal(IIF(transaction, 22, 33), (INT)FieldGet(2))
        }, FALSE)
END CLASS
END NAMESPACE
