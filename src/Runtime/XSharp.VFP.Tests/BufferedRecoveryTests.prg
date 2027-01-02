USING System
USING XSharp.RDD
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests

[Trait("Suite", "EmbeddedSQL")];
PUBLIC CLASS BufferedRecoveryTests
    [Fact];
    PUBLIC METHOD AcceptedCascadeRetriesOnlyCleanup() AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CreateRiCatalog()
            CREATE TABLE rp (id I PRIMARY KEY)
            INSERT INTO rp VALUES (1)
            CREATE TABLE rc (pid I REFERENCES rp)
            INSERT INTO rc VALUES (1)
            DbcManager.ActiveDatabase:FindTable("rc"):Relations[0]:RIInfo := "CCR"
            EnableRiTable("rc", TRUE)
            DbSelectArea("rp")
            EnableRiTable("rp", TRUE)
            Check.True(CursorSetProp("Buffering", 5))
            VAR table := (DBFVFP)RuntimeState.Workareas:CurrentWorkarea
            TRY
                REPLACE id WITH 2
                BEGIN USING VAR fault := TransactionFault{"unlock.record", "", 2}
                    Check.False(TableUpdate())
                    Check.Equal(DbTransactionOutcome.Committed, DbTransactionManager.LastOutcome)
                    Check.True(DbTransactionManager.CleanupPending)
                    Check.Equal(0, TxnLevel())
                    Check.Equal("11", (STRING)GetFldState(-1))
                    Check.False(TableUpdate())
                END USING
                BEGIN USING VAR counter := DbfWriteFault{table, 0}
                    Check.True(TableUpdate())
                    Check.False(DbTransactionManager.CleanupPending)
                    Check.Equal(0, counter:Attempts)
                END USING
                Check.Equal(0, (INT)TableRevert(TRUE))
                Check.True(Seek(2, "rp"))
                DbSelectArea("rc")
                Check.Equal(2, (INT)FieldGet(1))
            FINALLY
                DbTransactionManager.RetryCleanup()
                DbSelectArea("rp")
                TableRevert(TRUE)
            END TRY
        }, FALSE)

    [Theory, InlineData(2, FALSE), InlineData(2, TRUE), InlineData(3, FALSE), InlineData(3, TRUE), ;
        InlineData(4, FALSE), InlineData(4, TRUE), InlineData(5, FALSE), InlineData(5, TRUE)];
    PUBLIC METHOD AcceptedMemoSaveDoesNotRetryReleasedBlock(mode AS INT, eofRetry AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenMemoPair(mode)
            VAR table := (DBFVFP)RuntimeState.Workareas:CurrentWorkarea
            VAR first := BitConverter.ToInt32(table:GetRec(), 5)
            TRY
                REPLACE note WITH "second"
                BEGIN USING VAR fault := StorageWriteFault.MemoBlock(table, first)
                    Check.False(TableUpdate())
                    LOCAL ARRAY errors[1]
                    Check.Equal(1, (INT)AError(errors))
                    Check.Equal((INT)Subcodes.ERDD_WRITE, (INT)errors[1])
                    VAR attempts := fault:Attempts
                    Check.True(attempts > 0)
                    Check.Equal("111", (STRING)GetFldState(-1))
                    IF mode >= 4
                        Check.Equal(0, (INT)GetNextModified(0, "edits", TRUE))
                    ENDIF
                    Check.Equal("second", (STRING)CurVal("note"))
                    // An unlock can fail after release. The block may already belong to another memo.
                    Check.True(TableUpdate())
                    Check.Equal(attempts, fault:Attempts)
                END USING
                BEGIN USING VAR counter := DbfWriteFault{table, 0}
                    IF eofRetry
                        GO 0
                    ENDIF
                    Check.True(TableUpdate())
                    Check.True(TableUpdate())
                    Check.Equal(0, counter:Attempts)
                END USING
                Check.Equal(0, (INT)TableRevert(TRUE))
                DbSelectArea("writer")
                Check.True(IsRLocked())
                Check.Equal("original", (STRING)FieldGet(2))
                Check.True(DbUnlock())
                DbCloseAll()
                USE sample EXCLUSIVE
                Check.Equal(99, (INT)FieldGet(1))
                Check.Equal("original", (STRING)FieldGet(2))
            FINALLY
                IF Used("edits")
                    DbSelectArea("edits")
                    table:Refresh()
                    TableRevert(TRUE)
                ENDIF
                DbCloseAll()
            END TRY
        }, FALSE)

    [Theory, InlineData(2, FALSE), InlineData(3, FALSE), InlineData(4, FALSE), InlineData(5, FALSE), ;
        InlineData(2, TRUE), InlineData(3, TRUE), InlineData(4, TRUE), InlineData(5, TRUE)];
    PUBLIC METHOD AcceptedSaveRetainsCleanup(mode AS INT, header AS LOGIC) AS VOID
        RunRecovery(mode, TRUE, { table =>
            REPLACE qty WITH 8, note WITH "pending"
            // The replacement fault stream must not acquire locks for its temporary handle.
            IF header
                Check.True(RLock())
            ENDIF
            BEGIN USING VAR fault := IIF(header, (IDisposable)StorageWriteFault.Header(table), ;
                    (IDisposable)TransactionFault{"buffer.unlock", "", 2})
                Check.False(TableUpdate())
                Check.False(table:IsHot)
                Check.Equal("1111", (STRING)GetFldState(-1))
                IF mode == 5
                    GO 0
                ENDIF
                Check.False(TableUpdate())
                LOCAL ARRAY errors[1]
                Check.Equal(1, (INT)AError(errors))
                Check.Equal((INT)Subcodes.ERDD_WRITE, (INT)errors[1])
            END USING
            BEGIN USING VAR counter := DbfWriteFault{table, 0}
                Check.True(TableUpdate())
                Check.True(TableUpdate())
                Check.Equal(0, counter:Attempts)
            END USING
            Check.Equal(0, (INT)TableRevert(TRUE))
            USE
            AssertStoredTable(8, "pending")
        })

    [Theory, InlineData(1), InlineData(2)];
    PUBLIC METHOD AcceptedCleanupFailureStopsBatch(rows AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenMemoPair(5, TRUE)
            VAR table := (DBFVFP)RuntimeState.Workareas:CurrentWorkarea
            VAR first := BitConverter.ToInt32(table:GetRec(), 5)
            TRY
                REPLACE note WITH "second"
                GO 2
                REPLACE qty WITH 10
                GO 1
                BEGIN USING VAR fault := StorageWriteFault.MemoBlock(table, first)
                    LOCAL ARRAY failedRows[1]
                    Check.False(TableUpdate(rows, FALSE, "edits", "failedRows"))
                    Check.Equal(-1, (INT)failedRows[1])
                    Check.Equal(1, RecNo())
                    Check.Equal("111", (STRING)GetFldState(-1))
                    Check.Equal(2, (INT)GetNextModified(0, "edits", TRUE))
                END USING
                BEGIN USING VAR counter := DbfWriteFault{table, 0}
                    Check.True(TableUpdate(rows))
                    Check.Equal(1, counter:Attempts)
                    Check.True(TableUpdate(rows))
                    Check.Equal(1, counter:Attempts)
                END USING
                Check.Equal(0, (INT)TableRevert(TRUE))
                Check.Equal(10, (INT)CurVal("qty"))
            FINALLY
                IF Used("edits")
                    DbSelectArea("edits")
                    table:Refresh()
                    TableRevert(TRUE)
                ENDIF
                DbSelectArea("writer")
                DbUnlock()
                DbCloseAll()
            END TRY
            USE sample EXCLUSIVE
            Check.Equal(99, (INT)FieldGet(1))
            Check.Equal("original", (STRING)FieldGet(2))
            GO 2
            Check.Equal(10, (INT)FieldGet(1))
            Check.Equal("other", (STRING)FieldGet(2))
        }, FALSE)

    PRIVATE STATIC METHOD OpenMemoPair(mode AS INT, extra := FALSE AS LOGIC) AS VOID
        SET MULTILOCKS ON
        CREATE TABLE sample FREE (qty I, note M)
        INSERT INTO sample VALUES (7, "original")
        IF extra
            INSERT INTO sample VALUES (9, "other")
        ENDIF
        USE
        USE sample SHARED ALIAS writer
        USE sample AGAIN IN 0 SHARED ALIAS edits
        DbSelectArea("edits")
        Check.True(CursorSetProp("Buffering", mode))
        REPLACE note WITH "first"
        DbSelectArea("writer")
        Check.True(RLock())
        REPLACE qty WITH 99
        DbSelectArea("edits")
        Check.True(TableUpdate())

    [Theory, InlineData(2, 0, TRUE), InlineData(3, 0, TRUE), InlineData(4, 0, TRUE), InlineData(5, 0, TRUE), ;
        InlineData(2, 1, TRUE), InlineData(3, 1, TRUE), InlineData(4, 1, TRUE), InlineData(5, 1, TRUE), ;
        InlineData(2, 2, TRUE), InlineData(3, 2, TRUE), InlineData(4, 2, TRUE), InlineData(5, 2, TRUE), ;
        InlineData(2, 0, FALSE), InlineData(3, 0, FALSE), InlineData(4, 0, FALSE), InlineData(5, 0, FALSE)];
    PUBLIC METHOD RejectedSaveDoesNotRetry(mode AS INT, rows AS INT, shared AS LOGIC) AS VOID
        RunRecovery(mode, shared, { table =>
            REPLACE qty WITH 8, note WITH "pending"
            BEGIN USING VAR fault := DbfWriteFault{table}
                Check.False(TableUpdate(rows))
                Check.Equal(1, fault:Attempts)
                Check.False(table:IsHot)
                Check.Equal(1, RecNo())
                LOCAL ARRAY errors[1]
                Check.Equal(1, (INT)AError(errors))
                Check.Equal((INT)Subcodes.ERDD_WRITE, (INT)errors[1])
            END USING
            Check.Equal("1122", (STRING)GetFldState(-1))
            Check.Equal("pending", (STRING)FieldGet(3))
            Check.Equal(1, (INT)TableRevert(TRUE))
            Check.True(DbUnlock())
            Check.True(DbGoTo(2))
            USE
            AssertStoredTable(7, "original")
        })

    [Theory, InlineData(2, FALSE), InlineData(3, FALSE), InlineData(4, FALSE), InlineData(5, FALSE), ;
        InlineData(2, TRUE), InlineData(3, TRUE), InlineData(4, TRUE), InlineData(5, TRUE)];
    PUBLIC METHOD RejectedSaveRestoresKeys(mode AS INT, retry AS LOGIC) AS VOID
        RunRecovery(mode, TRUE, { table =>
            REPLACE qty WITH 8, note WITH "pending"
            BEGIN USING VAR fault := DbfWriteFault{table, 20}
                Check.False(TableUpdate())
                Check.Equal(1, fault:Attempts)
                Check.False(table:IsHot)
            END USING
            IF retry
                BEGIN USING VAR counter := DbfWriteFault{table, 0}
                    Check.True(TableUpdate())
                    Check.Equal(1, counter:Attempts)
                END USING
                Check.Equal(0, (INT)TableRevert(TRUE))
            ELSE
                Check.True(table:Refresh())
                Check.Equal(1, (INT)TableRevert(TRUE))
            ENDIF
            USE
            AssertStoredTable(IIF(retry, 8, 7), IIF(retry, "pending", "original"))
            Check.Equal(1884u, Check.ThrowsAny<Error>((Action){ =>
                INSERT INTO sample VALUES (3, IIF(retry, 8, 7), "duplicate")
            }):SubCode)
            Check.Equal(2, (INT)RecCount())
        })

    [Theory, InlineData(2), InlineData(3)];
    PUBLIC METHOD RejectedAutomaticSaveStaysOnRow(mode AS INT) AS VOID
        RunRecovery(mode, TRUE, { table =>
            REPLACE qty WITH 8, note WITH "pending"
            BEGIN USING VAR fault := DbfWriteFault{table}
                Check.ThrowsAny<Error>((Action){ => DbGoTo(2) })
                Check.Equal(1, fault:Attempts)
                Check.False(table:IsHot)
                Check.Equal(1, RecNo())
            END USING
            Check.Equal(1, (INT)TableRevert(TRUE))
            USE
            AssertStoredTable(7, "original")
        })

    PRIVATE STATIC METHOD RunRecovery(mode AS INT, shared AS LOGIC, work AS Action<DBFVFP>) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenIndexedTable(mode, shared)
            VAR table := (DBFVFP)RuntimeState.Workareas:CurrentWorkarea
            TRY
                work(table)
            FINALLY
                IF !table:Closed
                    table:Refresh()
                    TableRevert(TRUE)
                ENDIF
                DbCloseAll()
            END TRY
        }, FALSE)

    PRIVATE STATIC METHOD OpenIndexedTable(mode AS INT, shared AS LOGIC) AS VOID
        SET MULTILOCKS ON
        CREATE TABLE sample FREE (id I, qty I, note M)
        INSERT INTO sample VALUES (1, 7, "original")
        INSERT INTO sample VALUES (2, 9, "second")
        INDEX ON qty TAG byqty CANDIDATE
        INDEX ON PADR(note, 20) TAG bynote
        INDEX ON qty TAG live FOR !DELETED()
        USE
        IF shared
            USE sample SHARED
        ELSE
            USE sample EXCLUSIVE
        ENDIF
        Check.True(CursorSetProp("Buffering", mode))

    PRIVATE STATIC METHOD AssertStoredTable(qty AS INT, note AS STRING) AS VOID
        USE sample EXCLUSIVE
        Check.Equal(qty, (INT)FieldGet(2))
        Check.Equal(note, (STRING)FieldGet(3))
        FOREACH VAR tag IN <STRING>{"byqty", "live"}
            Check.True(Seek(qty, "sample", tag))
            Check.Equal(1, RecNo())
            Check.False(Seek(IIF(qty == 7, 8, 7), "sample", tag))
            SET ORDER TO (tag)
            GO TOP
            Check.Equal(1, RecNo())
            SKIP
            Check.Equal(2, RecNo())
            SKIP
            Check.True(Eof())
        NEXT
        Check.True(Seek(note, "sample", "bynote"))
        Check.Equal(1, RecNo())
        GO 1
END CLASS

END NAMESPACE
