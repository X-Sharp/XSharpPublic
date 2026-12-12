USING System
USING System.IO
USING System.Threading
USING XSharp.RDD
USING XSharp.RDD.Enums
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE FoxEmbeddedSql.Tests

    PUBLIC CLASS VfpLockingTests
        // Lower bounds measured in VFP 9.0.0.7423 using a second OS file handle.
        [Theory, InlineData(FALSE, 2034458211), InlineData(TRUE, 2139224096)];
        PUBLIC METHOD NativeRanges(wide AS LOGIC, first AS INT) AS VOID
            RunInEmbeddedSqlScope({ =>
                IF wide
                    CREATE TABLE shared_rows FREE (id I, txt C(254))
                ELSE
                    CREATE TABLE shared_rows FREE (id I, txt C(13))
                ENDIF
                INSERT INTO shared_rows VALUES (1, "one")
                INSERT INTO shared_rows VALUES (2, "two")
                IF wide
                    INDEX ON id TAG id
                ENDIF
                VAR path := ReopenLockTable()
                USING VAR probe := FileStream{path, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
                VAR size := probe:Length
                XunitAssert.True(RLock("0,1", "shared_rows"))
                CheckLockByte(probe, 2147483646, TRUE)
                CheckLockByte(probe, 2147483645, TRUE)
                CheckLockByte(probe, 2147483644, FALSE)
                UNLOCK RECORD 0
                CheckLockByte(probe, 2147483646, FALSE)
                CheckLockByte(probe, 2147483645, TRUE)
                XunitAssert.False(RLock("1,0,2,99", "shared_rows"))
                CheckLockByte(probe, 2147483646, FALSE)
                CheckLockByte(probe, 2147483644, FALSE)
                CheckLockByte(probe, 2147483645, TRUE)
                DbUnlock()
                XunitAssert.True(Flock())
                CheckLockByte(probe, first - 1, FALSE)
                CheckLockByte(probe, first, TRUE)
                CheckLockByte(probe, 2147483646, TRUE)
                CheckLockByte(probe, 2147483647, FALSE)
                DbUnlock()
                CheckLockByte(probe, first, FALSE)
                CheckLockByte(probe, 2147483646, FALSE)
                XunitAssert.Equal(size, probe:Length)
            }, FALSE)
            RETURN

        [Theory, InlineData("hold-file"), InlineData("hold-header"), InlineData("hold-row")];
        PUBLIC METHOD CompetingProcess(role AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE shared_rows FREE (id I, note M)
                INSERT INTO shared_rows VALUES (1, "one")
                INSERT INTO shared_rows VALUES (2, "two")
                INDEX ON id TAG id
                ReopenLockTable()
                VAR signal := "XSharp" + Guid.NewGuid():ToString("N")
                USING VAR finishSignal := EventWaitHandle{FALSE, EventResetMode.ManualReset, signal + "go"}
                USING VAR worker := TransactionWorker{role, signal}
                worker:WaitReady()
                VAR tries := RuntimeState.LockTries
                TRY
                    RuntimeState.LockTries := 1
                    XunitAssert.True(Seek(1, "shared_rows", "id"))
                    XunitAssert.Equal("one", (STRING)FieldGet(2))
                    XunitAssert.False(Flock())
                    RuntimeState.LastRddError := NULL
                    XunitAssert.Equal(role == "hold-header", RLock("1", "shared_rows"))
                    DbUnlock()
                    XunitAssert.Equal(role != "hold-file", RLock("2", "shared_rows"))
                    DbUnlock()
                    XunitAssert.Equal(role == "hold-row", RLock("0", "shared_rows"))
                    DbUnlock()
                    VAR rdd := RuntimeState.Workareas:CurrentWorkarea
                    XunitAssert.Equal(role == "hold-row", rdd:Append(FALSE))
                    RuntimeState.LastRddError := NULL
                    DbUnlock()
                FINALLY
                    finishSignal:Set()
                    RuntimeState.LockTries := tries
                END TRY
                XunitAssert.Equal(0, worker:Finish())
                XunitAssert.True(Flock())
                INSERT INTO shared_rows VALUES (4, "four")
                DbUnlock()
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE, FALSE), InlineData(FALSE, TRUE), InlineData(TRUE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD AppendProtection(fileLock AS LOGIC, commitChanges AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE shared_rows FREE (id I)
                INSERT INTO shared_rows VALUES (1)
                VAR path := ReopenLockTable()
                USING VAR probe := FileStream{path, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
                XunitAssert.True(MakeTransactable())
                IF fileLock
                    XunitAssert.True(Flock())
                ELSE
                    XunitAssert.True(RLock("0", "shared_rows"))
                ENDIF
                INSERT INTO shared_rows VALUES (2)
                CheckLockByte(probe, 2147483646, TRUE)
                BEGIN TRANSACTION
                INSERT INTO shared_rows VALUES (3)
                DbUnlock()
                CheckLockByte(probe, 2147483646, TRUE)
                IF commitChanges
                    END TRANSACTION
                ELSE
                    ROLLBACK
                ENDIF
                CheckLockByte(probe, 2147483646, FALSE)
                XunitAssert.Equal(IIF(commitChanges, 3, 2), (INT)RecCount())
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD LegacyLayout(structural AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE shared_rows FREE (txt C(8))
                INSERT INTO shared_rows VALUES ("one")
                INSERT INTO shared_rows VALUES ("two")
                IF structural
                    INDEX ON txt TAG txt
                ENDIF
                VAR path := (STRING)DbInfo(DBI_FULLPATH)
                DbCloseArea()
                // Simulate the legacy version byte with the original field offsets.
                USING VAR stream := FileStream{path, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
                stream:WriteByte(3)
                stream:Flush()
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", path, "shared_rows", TRUE, FALSE))
                VAR start := IIF(structural, 2147483646, 1073741824)
                XunitAssert.True(RLock("0,2", "shared_rows"))
                CheckLockByte(stream, start, TRUE)
                CheckLockByte(stream, IIF(structural, start - 2, start + 328 + 9), TRUE)
                DbUnlock()
                XunitAssert.True(Flock())
                CheckLockByte(stream, 1073741824, !structural)
                CheckLockByte(stream, 2147483646, TRUE)
                DbUnlock()
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ExplicitUnlockDeferred(commitChanges AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE shared_rows FREE (id I)
                INSERT INTO shared_rows VALUES (1)
                VAR path := ReopenLockTable()
                USING VAR probe := FileStream{path, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
                XunitAssert.True(MakeTransactable())
                CREATE CURSOR other_area (id I)
                BEGIN TRANSACTION
                BEGIN TRANSACTION
                XunitAssert.True(RLock("0,1", "shared_rows"))
                UNLOCK RECORD 0 IN shared_rows
                UNLOCK RECORD 1 IN shared_rows
                XunitAssert.Equal("OTHER_AREA", Alias():ToUpperInvariant())
                END TRANSACTION
                CheckLockByte(probe, 2147483646, TRUE)
                CheckLockByte(probe, 2147483645, TRUE)
                IF commitChanges
                    END TRANSACTION
                ELSE
                    ROLLBACK
                ENDIF
                CheckLockByte(probe, 2147483646, FALSE)
                CheckLockByte(probe, 2147483645, FALSE)
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ExtendedFormats(variableWidth AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                IF variableWidth
                    CREATE TABLE shared_rows FREE (id I, txt V(30) NULL, note M)
                ELSE
                    CREATE TABLE shared_rows FREE (id I AUTOINC NEXTVALUE 10, txt C(30), note M)
                ENDIF
                FOR VAR n := 1 TO 100
                    INSERT INTO shared_rows (txt, note) VALUES ("value", "memo")
                NEXT
                VAR path := ReopenLockTable()
                USING VAR probe := FileStream{path, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
                XunitAssert.Equal(IIF(variableWidth, 50, 49), probe:ReadByte())
                XunitAssert.True(RLock("1,100", "shared_rows"))
                CheckLockByte(probe, 2147483645, TRUE)
                CheckLockByte(probe, 2147483546, TRUE)
                CheckLockByte(probe, 2147483547, FALSE)
                DbUnlock()
                CheckLockByte(probe, 2147483546, FALSE)
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD BorrowHeader(commitChanges AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE shared_rows FREE (id I)
                VAR path := ReopenLockTable()
                USING VAR probe := FileStream{path, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", path, "second", TRUE, FALSE))
                XunitAssert.True(MakeTransactable())
                BEGIN TRANSACTION
                INSERT INTO shared_rows VALUES (1)
                XunitAssert.True(RLock("0", "second"))
                INSERT INTO second VALUES (2)
                CheckLockByte(probe, 2147483646, TRUE)
                IF commitChanges
                    END TRANSACTION
                ELSE
                    ROLLBACK
                ENDIF
                CheckLockByte(probe, 2147483646, FALSE)
                XunitAssert.True(RLock("0", "second"))
                CheckLockByte(probe, 2147483646, TRUE)
                UNLOCK RECORD 0 IN second
                CheckLockByte(probe, 2147483646, FALSE)
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD GenericLayout() AS VOID
            VAR scheme := XSharp.RDD.DbfLocking{}
            scheme:Initialize(DbfLockingModel.Clipper52)
            XunitAssert.Equal((INT64)1000000001, scheme:FileLockOffSet)
            XunitAssert.Equal((INT64)1000000002, scheme:RecnoOffSet(2, 20, 200))
            scheme:Initialize(DbfLockingModel.VoAnsi)
            XunitAssert.Equal((INT64)2147483649, scheme:FileLockOffSet)
            scheme:Initialize(DbfLockingModel.FoxPro)
            XunitAssert.Equal((INT64)1073741825, scheme:FileLockOffSet)
            XunitAssert.Equal((INT64)1073742044, scheme:RecnoOffSet(2, 20, 200))
            RETURN
    END CLASS
END NAMESPACE

STATIC FUNCTION ReopenLockTable() AS STRING
    VAR path := (STRING)DbInfo(DBI_FULLPATH)
    DbCloseArea()
    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", path, "shared_rows", TRUE, FALSE))
    RETURN path

STATIC FUNCTION CheckLockByte(probe AS FileStream, offset AS INT64, held AS LOGIC) AS VOID
    TRY
        probe:Lock(offset, 1)
    CATCH ex AS IOException
        XunitAssert.Equal(33, _AND(ex:HResult, 65535))
        XunitAssert.True(held, "Unexpected lock at " + offset:ToString())
        RETURN
    END TRY
    probe:Unlock(offset, 1)
    XunitAssert.False(held, "Missing lock at " + offset:ToString())
    RETURN
