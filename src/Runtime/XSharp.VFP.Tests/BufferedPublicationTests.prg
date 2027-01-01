USING System
USING System.IO
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests

[Trait("Suite", "EmbeddedSQL")];
CLASS BufferedPublicationTests
    [Theory, InlineData(2, 0, FALSE), InlineData(2, 0, TRUE), InlineData(2, 1, FALSE), InlineData(2, 1, TRUE), InlineData(2, 2, FALSE), InlineData(2, 2, TRUE), ;
        InlineData(3, 0, FALSE), InlineData(3, 0, TRUE), InlineData(3, 1, FALSE), InlineData(3, 1, TRUE), InlineData(3, 2, FALSE), InlineData(3, 2, TRUE), ;
        InlineData(4, 0, FALSE), InlineData(4, 0, TRUE), InlineData(4, 1, FALSE), InlineData(4, 1, TRUE), InlineData(4, 2, FALSE), InlineData(4, 2, TRUE), ;
        InlineData(5, 0, FALSE), InlineData(5, 0, TRUE), InlineData(5, 1, FALSE), InlineData(5, 1, TRUE), InlineData(5, 2, FALSE), InlineData(5, 2, TRUE)];
    METHOD BufferingPublication(mode AS INT, save AS INT, writerKey AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE sample FREE (id I, qty I, note M)
            INSERT INTO sample VALUES (10, 7, "original")
            INSERT INTO sample VALUES (20, 8, "second")
            INDEX ON id TAG byid
            USE
            USE sample SHARED ALIAS writer
            USE sample AGAIN IN 0 SHARED ALIAS edits
            DbSelectArea("edits")
            Check.True(CursorSetProp("Buffering", mode))
            REPLACE id WITH 30, note WITH "pending"
            DbSelectArea("writer")
            Check.True(RLock())
            IF writerKey
                REPLACE id WITH 5, qty WITH 99
            ELSE
                REPLACE qty WITH 99
            ENDIF
            DbSelectArea("edits")
            IF save == 1
                GO 2
            ELSE
                Check.True(TableUpdate(IIF(save == 2, 1, 0)))
                Check.Equal("pending", (STRING)FieldGet(3))
                Check.Equal("1111", (STRING)GetFldState(-1))
            ENDIF
            DbSelectArea("writer")
            Check.True(IsRLocked())
            Check.Equal("original", (STRING)FieldGet(3))
            Check.True(DbUnlock())
            Check.False(IsRLocked())
            DbSelectArea("edits")
            TableRevert(TRUE)
            USE IN writer
            USE
            USE sample EXCLUSIVE
            Check.Equal(IIF(writerKey, 5, 10), (INT)FieldGet(1))
            Check.Equal(99, (INT)FieldGet(2))
            Check.Equal("original", (STRING)FieldGet(3))
            SET ORDER TO byid
            GO TOP
            Check.Equal(1, FoxRecNo())
            SKIP
            Check.Equal(2, FoxRecNo())
            SKIP
            Check.True(Eof())
            GO BOTTOM
            Check.Equal(2, FoxRecNo())
            SKIP -1
            Check.Equal(1, FoxRecNo())
            Check.False(DbSeek(30))
            Check.True(DbSeek(IIF(writerKey, 5, 10)))
        }, FALSE)

    [Theory, InlineData(2, 0), InlineData(2, 1), InlineData(3, 0), InlineData(3, 1), ;
        InlineData(4, 0), InlineData(4, 1), InlineData(5, 0), InlineData(5, 1), InlineData(2, 2), InlineData(3, 2), InlineData(4, 2), InlineData(5, 2)];
    METHOD BufferingPublicationTransaction(mode AS INT, rollback AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE sample FREE (id I, qty I, note M)
            INSERT INTO sample VALUES (10, 7, "original")
            INDEX ON id TAG byid
            USE
            USE sample SHARED ALIAS writer
            USE sample AGAIN IN 0 SHARED ALIAS edits
            DbSelectArea("edits")
            Check.True(MakeTransactable())
            Check.True(CursorSetProp("Buffering", mode))
            REPLACE id WITH 30, note WITH "pending"
            BEGIN TRANSACTION
                IF rollback == 2
                    BEGIN TRANSACTION
                ENDIF
                DbSelectArea("writer")
                Check.True(RLock())
                REPLACE qty WITH 99
                DbSelectArea("edits")
                Check.True(TableUpdate())
                Check.Equal("pending", (STRING)FieldGet(3))
                DbSelectArea("writer")
                Check.True(DbUnlock())
                Check.Equal("original", (STRING)FieldGet(3))
            IF rollback != 0
                ROLLBACK
            ELSE
                END TRANSACTION
            ENDIF
            IF rollback == 2
                END TRANSACTION
            ENDIF
            DbSelectArea("edits")
            Check.Equal(IIF(rollback != 0, "pending", "original"), (STRING)FieldGet(3))
            TableRevert(TRUE)
            USE IN writer
            USE
            USE sample EXCLUSIVE
            Check.Equal("original", (STRING)FieldGet(3))
            Check.Equal(IIF(rollback != 0, 7, 99), (INT)FieldGet(2))
            SET ORDER TO byid
            Check.False(DbSeek(30))
            Check.True(DbSeek(10))
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingRepeatedPublication(writerFirst AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE sample FREE (qty I, note M, optional M NULL)
            INSERT INTO sample VALUES (7, "original", NULL)
            VAR memoPath := Path.ChangeExtension((STRING)DbInfo(DBI_FULLPATH), ".fpt")
            VAR original := BitConverter.ToInt32(RuntimeState.Workareas:CurrentWorkarea:GetRec(), 5)
            USE
            IF writerFirst
                USE sample SHARED ALIAS writer
                USE sample AGAIN IN 0 SHARED ALIAS edits
            ELSE
                USE sample SHARED ALIAS edits
                USE sample AGAIN IN 0 SHARED ALIAS writer
            ENDIF
            DbSelectArea("edits")
            Check.True(CursorSetProp("Buffering", 5))
            REPLACE note WITH "first", optional WITH "one"
            DbSelectArea("writer")
            Check.True(RLock())
            REPLACE qty WITH 99
            DbSelectArea("edits")
            Check.True(TableUpdate())
            Check.Equal("first", (STRING)FieldGet(2))
            VAR first := BitConverter.ToInt32(RuntimeState.Workareas:CurrentWorkarea:GetRec(), 5)
            VAR firstOptional := BitConverter.ToInt32(RuntimeState.Workareas:CurrentWorkarea:GetRec(), 9)
            REPLACE note WITH "", optional WITH "two"
            Check.True(TableUpdate())
            Check.Equal("", (STRING)FieldGet(2))
            VAR secondOptional := BitConverter.ToInt32(RuntimeState.Workareas:CurrentWorkarea:GetRec(), 9)
            REPLACE note WITH "last", optional WITH NULL
            Check.True(TableUpdate())
            VAR last := BitConverter.ToInt32(RuntimeState.Workareas:CurrentWorkarea:GetRec(), 5)
            DbSelectArea("writer")
            Check.Equal("original", (STRING)FieldGet(2))
            Check.True(IsNull(FieldGet(3)))
            Check.True(DbUnlock())
            USE IN edits
            USE
            USE sample EXCLUSIVE
            Check.Equal(99, (INT)FieldGet(1))
            Check.Equal("original", (STRING)FieldGet(2))
            Check.True(IsNull(FieldGet(3)))
            USE
            Check.Equal(1, MemoType(memoPath, original))
            Check.Equal(1001, MemoType(memoPath, first))
            Check.Equal(1001, MemoType(memoPath, last))
            Check.Equal(1001, MemoType(memoPath, firstOptional))
            Check.Equal(1001, MemoType(memoPath, secondOptional))
        }, FALSE)


    [Theory, InlineData("stage.record"), InlineData("stage.memo"), InlineData("stage.key")];
    METHOD BufferingPublicationFailure(operation AS STRING) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE sample FREE (id I, qty I, note M)
            INSERT INTO sample VALUES (10, 7, "original")
            INDEX ON id TAG byid
            USE
            USE sample SHARED ALIAS writer
            USE sample AGAIN IN 0 SHARED ALIAS edits
            DbSelectArea("edits")
            Check.True(MakeTransactable())
            Check.True(CursorSetProp("Buffering", 5))
            REPLACE id WITH 30, note WITH "pending"
            BEGIN TRANSACTION
                DbSelectArea("writer")
                Check.True(RLock())
                REPLACE qty WITH 99
                DbSelectArea("edits")
                USING VAR fault := TransactionFault{operation}
                Check.False(TableUpdate())
                Check.Equal("pending", (STRING)FieldGet(3))
                Check.Equal("1212", (STRING)GetFldState(-1))
                Check.True(TableUpdate())
                DbSelectArea("writer")
                Check.Equal("original", (STRING)FieldGet(3))
                Check.True(DbUnlock())
            END TRANSACTION
            USE IN edits
            USE
            USE sample EXCLUSIVE
            Check.Equal("original", (STRING)FieldGet(3))
            SET ORDER TO byid
            Check.True(DbSeek(10))
            Check.False(DbSeek(30))
        }, FALSE)

    [Theory, InlineData(0), InlineData(1), InlineData(2)];
    METHOD BufferingPublicationIndexes(kind AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE sample FREE (id I, qty I, note M)
            INSERT INTO sample VALUES (10, 7, "original")
            INSERT INTO sample VALUES (20, 8, "second")
            SWITCH kind
            CASE 0
                INDEX ON id TAG byid CANDIDATE
            CASE 1
                INDEX ON id TAG byid UNIQUE
            CASE 2
                INDEX ON id TAG byid FOR qty > 0
            END SWITCH
            USE
            USE sample SHARED ALIAS writer
            USE sample AGAIN IN 0 SHARED ALIAS edits
            DbSelectArea("edits")
            Check.True(CursorSetProp("Buffering", 5))
            REPLACE id WITH 30, note WITH "pending"
            DbSelectArea("writer")
            Check.True(RLock())
            REPLACE id WITH 5, qty WITH -1
            DbSelectArea("edits")
            IF kind == 0
                Check.False(TableUpdate())
                Check.Equal(1585u, ((Error)RuntimeState.LastRddError):SubCode)
                Check.True(TableUpdate(0, TRUE))
            ELSE
                Check.True(TableUpdate())
            ENDIF
            DbSelectArea("writer")
            Check.True(DbUnlock())
            USE IN edits
            USE
            USE sample EXCLUSIVE
            SET ORDER TO byid
            GO TOP
            IF kind == 1
                Check.Equal(1, FoxRecNo())
                SKIP
            ENDIF
            Check.Equal(2, FoxRecNo())
            SKIP
            IF kind == 0
                Check.Equal(1, FoxRecNo())
                SKIP
            ENDIF
            Check.True(Eof())
            Check.Equal(kind == 0, DbSeek(30))
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingPublicationMultipleWriters(memo AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE sample FREE (id I, qty I, note M)
            INSERT INTO sample VALUES (10, 7, "original")
            INDEX ON id TAG byid
            USE
            USE sample SHARED ALIAS writer
            USE sample AGAIN IN 0 SHARED ALIAS other
            USE sample AGAIN IN 0 SHARED ALIAS edits
            DbSelectArea("edits")
            Check.True(CursorSetProp("Buffering", 5))
            REPLACE id WITH 30, note WITH "pending"
            DbSelectArea("writer")
            Check.True(RLock())
            REPLACE qty WITH 99
            DbSelectArea("other")
            Check.True(RLock())
            REPLACE qty WITH 22
            IF memo
                REPLACE note WITH "other"
            ENDIF
            DbSelectArea("edits")
            Check.True(TableUpdate())
            DbSelectArea("writer")
            Check.True(DbUnlock())
            USE IN edits
            USE IN other
            USE
            USE sample EXCLUSIVE
            Check.Equal(99, (INT)FieldGet(2))
            Check.Equal("original", (STRING)FieldGet(3))
            SET ORDER TO byid
            Check.True(DbSeek(10))
            Check.False(DbSeek(30))
            GO TOP
            SKIP
            Check.True(Eof())
        }, FALSE)

    [Theory, InlineData(3), InlineData(5)];
    METHOD BufferingPublicationMemoKey(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE sample FREE (qty I, payload M)
            INSERT INTO sample VALUES (7, "original")
            INSERT INTO sample VALUES (8, "second")
            INDEX ON PADR(LEFT(payload, 10), 10) TAG bynote
            SET ORDER TO bynote
            Check.True(DbSeek("original"))
            USE
            USE sample SHARED ALIAS writer
            USE sample AGAIN IN 0 SHARED ALIAS edits
            DbSelectArea("edits")
            Check.True(CursorSetProp("Buffering", mode))
            REPLACE payload WITH "pending"
            DbSelectArea("writer")
            Check.True(RLock())
            REPLACE qty WITH 99
            DbSelectArea("edits")
            Check.True(TableUpdate())
            SET ORDER TO bynote
            Check.True(DbSeek("pending"))
            DbSelectArea("writer")
            Check.Equal("original", (STRING)FieldGet(2))
            Check.True(DbUnlock())
            USE IN edits
            USE
            USE sample EXCLUSIVE
            SET ORDER TO bynote
            Check.True(DbSeek("original"))
            Check.False(DbSeek("pending"))
            GO TOP
            Check.Equal(1, FoxRecNo())
            SKIP
            Check.Equal(2, FoxRecNo())
            SKIP
            Check.True(Eof())
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingPublicationDiscard(refresh AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE sample FREE (qty I, note M)
            INSERT INTO sample VALUES (7, "original")
            VAR memoPath := Path.ChangeExtension((STRING)DbInfo(DBI_FULLPATH), ".fpt")
            VAR original := BitConverter.ToInt32(RuntimeState.Workareas:CurrentWorkarea:GetRec(), 5)
            USE
            USE sample SHARED ALIAS writer
            USE sample AGAIN IN 0 SHARED ALIAS edits
            DbSelectArea("edits")
            Check.True(CursorSetProp("Buffering", 5))
            REPLACE note WITH "pending"
            DbSelectArea("writer")
            Check.True(RLock())
            REPLACE qty WITH 99
            DbSelectArea("edits")
            Check.True(TableUpdate())
            VAR pending := BitConverter.ToInt32(RuntimeState.Workareas:CurrentWorkarea:GetRec(), 5)
            DbSelectArea("writer")
            IF refresh
                Check.True(RuntimeState.Workareas:CurrentWorkarea:Refresh())
            ELSE
                DbInfo(DBI_ROLLBACK)
            ENDIF
            Check.True(DbUnlock())
            USE IN edits
            USE
            USE sample EXCLUSIVE
            Check.Equal(7, (INT)FieldGet(1))
            Check.Equal("pending", (STRING)FieldGet(2))
            USE
            Check.Equal(1001, MemoType(memoPath, original))
            Check.Equal(1, MemoType(memoPath, pending))
        }, FALSE)

    #pragma options ("az", ON)
    PRIVATE STATIC METHOD MemoType(path AS STRING, block AS INT) AS INT
        VAR bytes := File.ReadAllBytes(path)
        VAR blockSize := bytes[6] * 256 + bytes[7]
        VAR offset := block * blockSize
        RETURN bytes[offset] * 16777216 + bytes[offset + 1] * 65536 + bytes[offset + 2] * 256 + bytes[offset + 3]
    #pragma options ("az", OFF)

END CLASS

END NAMESPACE
