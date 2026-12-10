USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Reflection
USING System.Text
USING Xunit

#include "FoxProSql.xh"

BEGIN NAMESPACE FoxEmbeddedSql.Tests

    PUBLIC CLASS DbcWriteTransactionTests
        [Fact];
        PUBLIC METHOD RollbackRestoresDbfMemoAndCdx() AS VOID
            RunInEmbeddedSqlScope({ => TestDbcWriteTransactionRollback() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD CommitKeepsChangesAndRemovesJournal() AS VOID
            RunInEmbeddedSqlScope({ => TestDbcWriteTransactionCommit() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD NestedRollbackPreservesOuterScopeChanges() AS VOID
            RunInEmbeddedSqlScope({ => TestDbcWriteTransactionNestedRollback() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD PublicTransactionCommandsSupportNestedRollback() AS VOID
            RunInEmbeddedSqlScope({ => TestPublicTransactionCommandsSupportNestedRollback() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD PublicRollbackDiscardsPendingRecordChanges() AS VOID
            RunInEmbeddedSqlScope({ => TestPublicRollbackDiscardsPendingRecordChanges() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD TransactionCommandsRequireAnActiveScope() AS VOID
            RunInEmbeddedSqlScope({ => TestTransactionCommandsRequireAnActiveScope() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD PublicTransactionCommandsEnforceNestingLimit() AS VOID
            RunInEmbeddedSqlScope({ => TestPublicTransactionCommandsEnforceNestingLimit() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD PublicTransactionsRejectCrossDatabaseAndDdlWrites() AS VOID
            RunInEmbeddedSqlScope({ => TestPublicTransactionsRejectCrossDatabaseAndDdlWrites() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD PublicRollbackRestoresDynamicallyEnlistedAreas() AS VOID
            RunInEmbeddedSqlScope({ => TestPublicRollbackRestoresDynamicallyEnlistedAreas() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD ModifiedRecordLocksLastUntilOuterCompletion() AS VOID
            RunInEmbeddedSqlScope({ => TestModifiedRecordLocksLastUntilOuterCompletion() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD ClosingATransactionWorkareaRollsBack() AS VOID
            RunInEmbeddedSqlScope({ => TestClosingATransactionWorkareaRollsBack() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD FreeTableWritesRemainOutsideTransactions() AS VOID
            RunInEmbeddedSqlScope({ => TestFreeTableWritesRemainOutsideTransactions() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD TransactionScopesRequireLifoCompletion() AS VOID
            RunInEmbeddedSqlScope({ => TestDbcWriteTransactionLifo() }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD OpenRecoversAnInterruptedWrite() AS VOID
            RunInEmbeddedSqlScope({ => TestDbcWriteTransactionCrashRecovery(FALSE) }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD RecoveryRejectsUndoOutsideParticipants() AS VOID
            RunInEmbeddedSqlScope({ => TestDbcWriteTransactionCrashRecovery(TRUE) }, FALSE)
            RETURN
    END CLASS

END NAMESPACE

FUNCTION TestDbcWriteTransactionRollback() AS VOID
    LOCAL databasePath AS STRING
    LOCAL tablePath AS STRING
    LOCAL transaction AS OBJECT
    LOCAL area AS XSharp.RDD.DBFVFP
    LOCAL originalRecordPrefix := BYTE[]{5} AS BYTE[]
    databasePath := System.IO.Path.Combine(SetDefault(), "txn_rollback.dbc")
    tablePath := CreateDbcTransactionTestTable(databasePath)
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "txn_rows", FALSE, FALSE))
    DbGoTop()
    area := GetCurrentDbcTestArea()
    originalRecordPrefix[1] := 0x20
    originalRecordPrefix[2] := 1
    transaction := BeginTestDbcWriteTransaction(databasePath)
    TRY
        FieldPut(1, 2)
        FieldPut(2, "after")
        FieldPut(3, Replicate("changed memo ", 80))
        DbCommit()
        Xunit.Assert.Equal(2, (INT)FieldGet(1))
        Xunit.Assert.Equal("after", AllTrim((STRING)FieldGet(2)))
        Xunit.Assert.True(TestDbcJournalContainsUndo(databasePath, tablePath, GetTestDbfFirstRecordOffset(area), originalRecordPrefix), ;
            "The journal must contain the original DBF record bytes")
        CompleteTestDbcWriteTransaction(transaction, "Rollback")
        transaction := NULL

        Xunit.Assert.Equal(1, ReadDbfFirstRecordId(area))
        Xunit.Assert.Equal("TXN_ROWS", Alias(), StringComparer.OrdinalIgnoreCase)
        DbSetOrder(0)
        DbGoTop()
        Xunit.Assert.Equal(1, ReadDbfFirstRecordId(area))
        Xunit.Assert.Equal(1, (INT)FieldGet(1))
        Xunit.Assert.Equal("before", AllTrim((STRING)FieldGet(2)))
        Xunit.Assert.Equal("original memo", (STRING)FieldGet(3))
        Xunit.Assert.True(DbSetOrder("txn_id"))
        Xunit.Assert.True(DbSeek(1), "The CDX key should be restored with the record")
        Xunit.Assert.False(DbSeek(2), "The rolled-back CDX key must not remain")
        Xunit.Assert.False(File.Exists(databasePath + ".xsharp-txn"))
    FINALLY
        IF transaction != NULL
            CompleteTestDbcWriteTransaction(transaction, "Rollback")
        ENDIF
    END TRY
    RETURN

FUNCTION TestDbcWriteTransactionCommit() AS VOID
    LOCAL databasePath AS STRING
    LOCAL tablePath AS STRING
    LOCAL transaction AS OBJECT
    databasePath := System.IO.Path.Combine(SetDefault(), "txn_commit.dbc")
    tablePath := CreateDbcTransactionTestTable(databasePath)
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "txn_rows", FALSE, FALSE))
    LOCAL openedArea := (XSharp.RDD.DBFVFP)RuntimeState.Workareas:GetRDD(Select()) AS XSharp.RDD.DBFVFP
    Xunit.Assert.Equal(System.IO.Path.GetFullPath(databasePath), System.IO.Path.GetFullPath(openedArea:DbcName), StringComparer.OrdinalIgnoreCase)
    DbGoTop()
    transaction := BeginTestDbcWriteTransaction(databasePath)
    TRY
        FieldPut(1, 3)
        FieldPut(2, "committed")
        FieldPut(3, "committed memo")
        DbCommit()
        CompleteTestDbcWriteTransaction(transaction, "Commit")
        transaction := NULL
        Xunit.Assert.False(File.Exists(databasePath + ".xsharp-txn"))

        USE IN txn_rows
        Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "txn_rows", FALSE, FALSE))
        DbGoTop()
        Xunit.Assert.Equal(3, (INT)FieldGet(1))
        Xunit.Assert.Equal("committed", AllTrim((STRING)FieldGet(2)))
        Xunit.Assert.Equal("committed memo", (STRING)FieldGet(3))
        Xunit.Assert.True(DbSetOrder("txn_id"))
        Xunit.Assert.True(DbSeek(3), "The committed CDX key should remain searchable")
    FINALLY
        IF transaction != NULL
            CompleteTestDbcWriteTransaction(transaction, "Rollback")
        ENDIF
    END TRY
    RETURN

FUNCTION TestDbcWriteTransactionNestedRollback() AS VOID
    LOCAL databasePath AS STRING
    LOCAL tablePath AS STRING
    LOCAL transaction AS OBJECT
    LOCAL nested AS OBJECT
    databasePath := System.IO.Path.Combine(SetDefault(), "txn_nested.dbc")
    tablePath := CreateDbcTransactionTestTable(databasePath)
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "txn_rows", FALSE, FALSE))
    DbGoTop()
    transaction := BeginTestDbcWriteTransaction(databasePath)
    FieldPut(1, 2)
    FieldPut(2, "outer")
    DbCommit()
    nested := BeginNestedTestDbcWriteTransaction(transaction)
    TRY
        FieldPut(1, 4)
        FieldPut(2, "nested")
        DbCommit()
        CompleteTestDbcWriteTransaction(nested, "Rollback")
        nested := NULL
        CompleteTestDbcWriteTransaction(transaction, "Commit")
        transaction := NULL

        DbGoTop()
        Xunit.Assert.Equal(2, (INT)FieldGet(1))
        Xunit.Assert.Equal("outer", AllTrim((STRING)FieldGet(2)))
        Xunit.Assert.False(File.Exists(databasePath + ".xsharp-txn"))
    FINALLY
        IF nested != NULL
            CompleteTestDbcWriteTransaction(nested, "Rollback")
        ENDIF
        IF transaction != NULL
            CompleteTestDbcWriteTransaction(transaction, "Rollback")
        ENDIF
    END TRY
    RETURN

FUNCTION TestPublicTransactionCommandsSupportNestedRollback() AS VOID
    LOCAL databasePath AS STRING
    LOCAL tablePath AS STRING
    databasePath := System.IO.Path.Combine(SetDefault(), "txn_public_nested.dbc")
    tablePath := CreateDbcTransactionTestTable(databasePath)
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "txn_rows", FALSE, FALSE))
    DbGoTop()

    BEGIN TRANSACTION
    Xunit.Assert.Equal(1, TxnLevel())
    FieldPut(1, 2)
    FieldPut(2, "outer")

    BEGIN TRANSACTION
    Xunit.Assert.Equal(2, TxnLevel())
    FieldPut(1, 3)
    FieldPut(2, "inner")
    FieldPut(3, "inner memo")
    ROLLBACK
    Xunit.Assert.Equal(1, TxnLevel())
    DbGoTop()
    Xunit.Assert.Equal(2, (INT)FieldGet(1))
    Xunit.Assert.Equal("outer", AllTrim((STRING)FieldGet(2)))
    Xunit.Assert.Equal("original memo", (STRING)FieldGet(3))

    BEGIN TRANSACTION
    FieldPut(1, 5)
    END TRANSACTION
    Xunit.Assert.Equal(1, TxnLevel())
    BEGIN TRANSACTION
    FieldPut(1, 6)
    ROLLBACK
    DbGoTop()
    Xunit.Assert.Equal(5, (INT)FieldGet(1))
    FieldPut(2, "outer final")

    END TRANSACTION
    Xunit.Assert.Equal(0, TxnLevel())
    USE IN txn_rows
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "txn_rows", FALSE, FALSE))
    DbGoTop()
    Xunit.Assert.Equal(5, (INT)FieldGet(1))
    Xunit.Assert.Equal("outer final", AllTrim((STRING)FieldGet(2)))
    Xunit.Assert.Equal("original memo", (STRING)FieldGet(3))
    Xunit.Assert.True(DbSetOrder("txn_id"))
    Xunit.Assert.True(DbSeek(5), "A nested commit should remain searchable after the outer commit")
    Xunit.Assert.False(File.Exists(databasePath + ".xsharp-txn"))
    RETURN

FUNCTION TestPublicRollbackDiscardsPendingRecordChanges() AS VOID
    LOCAL databasePath AS STRING
    LOCAL tablePath AS STRING
    databasePath := System.IO.Path.Combine(SetDefault(), "txn_public_pending_rollback.dbc")
    tablePath := CreateDbcTransactionTestTable(databasePath)
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "txn_rows", FALSE, FALSE))
    DbGoTop()

    BEGIN TRANSACTION
    FieldPut(1, 9)
    FieldPut(2, "pending")
    ROLLBACK
    Xunit.Assert.Equal(0, TxnLevel())
    DbCommit()
    USE IN txn_rows
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "txn_rows", FALSE, FALSE))
    DbGoTop()
    Xunit.Assert.Equal(1, (INT)FieldGet(1))
    Xunit.Assert.Equal("before", AllTrim((STRING)FieldGet(2)))
    Xunit.Assert.False(File.Exists(databasePath + ".xsharp-txn"))
    RETURN

FUNCTION TestTransactionCommandsRequireAnActiveScope() AS VOID
    LOCAL endRejected := FALSE AS LOGIC
    LOCAL rollbackRejected := FALSE AS LOGIC
    TRY
        END TRANSACTION
    CATCH
        endRejected := TRUE
    END TRY
    TRY
        ROLLBACK
    CATCH
        rollbackRejected := TRUE
    END TRY
    Xunit.Assert.True(endRejected, "END TRANSACTION must reject a missing transaction")
    Xunit.Assert.True(rollbackRejected, "ROLLBACK must reject a missing transaction")
    Xunit.Assert.Equal(0, TxnLevel())
    RETURN

FUNCTION TestPublicTransactionCommandsEnforceNestingLimit() AS VOID
    LOCAL rejectedSixthLevel := FALSE AS LOGIC
    BEGIN TRANSACTION
    BEGIN TRANSACTION
    BEGIN TRANSACTION
    BEGIN TRANSACTION
    BEGIN TRANSACTION
    Xunit.Assert.Equal(5, TxnLevel())
    TRY
        BEGIN TRANSACTION
    CATCH
        rejectedSixthLevel := TRUE
    END TRY
    Xunit.Assert.True(rejectedSixthLevel, "A sixth transaction level must be rejected")
    Xunit.Assert.Equal(5, TxnLevel())
    ROLLBACK
    ROLLBACK
    ROLLBACK
    ROLLBACK
    ROLLBACK
    Xunit.Assert.Equal(0, TxnLevel())
    RETURN

FUNCTION TestPublicTransactionsRejectCrossDatabaseAndDdlWrites() AS VOID
    LOCAL firstDatabase AS STRING
    LOCAL secondDatabase AS STRING
    LOCAL firstTable AS STRING
    LOCAL secondTable AS STRING
    LOCAL secondArea AS XSharp.RDD.DBFVFP
    LOCAL firstArea AS XSharp.RDD.DBFVFP
    LOCAL crossDatabaseRejected := FALSE AS LOGIC
    LOCAL ddlRejected := FALSE AS LOGIC
    firstDatabase := System.IO.Path.Combine(SetDefault(), "txn_first.dbc")
    secondDatabase := System.IO.Path.Combine(SetDefault(), "txn_second.dbc")
    firstTable := CreateDbcTransactionTestTable(firstDatabase)
    secondTable := CreateDbcTransactionTestTable(secondDatabase, "txn_second_rows")
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", firstTable, "txn_first", FALSE, FALSE))
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", secondTable, "txn_second", FALSE, FALSE))
    firstArea := (XSharp.RDD.DBFVFP)RuntimeState.Workareas:GetRDD(RuntimeState.Workareas:FindAlias("txn_first"))
    secondArea := (XSharp.RDD.DBFVFP)RuntimeState.Workareas:GetRDD(RuntimeState.Workareas:FindAlias("txn_second"))
    Xunit.Assert.Equal(System.IO.Path.GetFullPath(firstDatabase), System.IO.Path.GetFullPath(firstArea:DbcName), StringComparer.OrdinalIgnoreCase)
    Xunit.Assert.Equal(System.IO.Path.GetFullPath(secondDatabase), System.IO.Path.GetFullPath(secondArea:DbcName), StringComparer.OrdinalIgnoreCase)
    DbSelectArea("txn_second")
    DbGoTop()
    Xunit.Assert.True((INT)FieldGet(1) == 1, "The second test table must start with its seed row")
    Xunit.Assert.Equal("before", AllTrim((STRING)FieldGet(2)))
    DbSelectArea("txn_first")
    DbGoTop()

    BEGIN TRANSACTION
    Xunit.Assert.True(RLock())
    FieldPut(1, 2)
    FieldPut(2, "first")
    DbCommit()
    Xunit.Assert.True(File.Exists(firstDatabase + ".xsharp-txn"), "The first write should create the DBC journal")
    TRY
        DbSelectArea("txn_second")
        DbGoTop()
        Xunit.Assert.True(RLock())
        FieldPut(1, 2)
        FieldPut(2, "second")
        crossDatabaseRejected := !secondArea:IsHot
    CATCH
        crossDatabaseRejected := TRUE
    END TRY
    Xunit.Assert.True(crossDatabaseRejected, "A transaction must reject a write to a second DBC")
    Xunit.Assert.True(ReadDbfFirstRecordId(secondArea) == 1, "A rejected write must not alter the second DBC's DBF")
    Xunit.Assert.Equal("before", AllTrim((STRING)secondArea:GetValue(2)))
    TRY
        CREATE TABLE txn_forbidden (id I)
    CATCH
        ddlRejected := TRUE
    END TRY
    Xunit.Assert.True(ddlRejected, "Structural SQL must be rejected during a transaction")
    Xunit.Assert.Equal(1, TxnLevel())
    DbSelectArea("txn_second")
    ROLLBACK
    Xunit.Assert.Equal(0, TxnLevel())

    DbSelectArea("txn_first")
    DbGoTop()
    Xunit.Assert.Equal(1, (INT)FieldGet(1))
    DbSelectArea("txn_second")
    DbGoTop()
    FieldPut(1, 1)
    FieldPut(2, "before")
    Xunit.Assert.True(DbCommit())
    DbUnLock()
    DbGoTop()
    Xunit.Assert.Equal(1, (INT)FieldGet(1))
    Xunit.Assert.Equal("before", AllTrim((STRING)FieldGet(2)))
    RETURN

FUNCTION TestPublicRollbackRestoresDynamicallyEnlistedAreas() AS VOID
    LOCAL databasePath AS STRING
    LOCAL firstTable AS STRING
    LOCAL secondTable AS STRING
    databasePath := System.IO.Path.Combine(SetDefault(), "txn_dynamic.dbc")
    firstTable := CreateDbcTransactionTestTable(databasePath)
    secondTable := CreateDbcTransactionTestTable(databasePath, "txn_second_rows", FALSE)
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", firstTable, "txn_first", FALSE, FALSE))
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", secondTable, "txn_second", FALSE, FALSE))

    BEGIN TRANSACTION
    DbSelectArea("txn_first")
    DbGoTop()
    FieldPut(1, 11)
    FieldPut(2, "first changed")
    FieldPut(3, "first changed memo")
    DbCommit()
    Xunit.Assert.True(File.Exists(databasePath + ".xsharp-txn"))

    DbSelectArea("txn_second")
    DbGoTop()
    FieldPut(1, 12)
    FieldPut(2, "second changed")
    FieldPut(3, "second changed memo")
    DbCommit()
    ROLLBACK
    Xunit.Assert.Equal(0, TxnLevel())

    DbSelectArea("txn_first")
    DbGoTop()
    Xunit.Assert.Equal(1, (INT)FieldGet(1))
    Xunit.Assert.Equal("before", AllTrim((STRING)FieldGet(2)))
    Xunit.Assert.Equal("original memo", (STRING)FieldGet(3))
    Xunit.Assert.True(DbSetOrder("txn_id"))
    Xunit.Assert.True(DbSeek(1))
    Xunit.Assert.False(DbSeek(11))

    DbSelectArea("txn_second")
    DbGoTop()
    Xunit.Assert.Equal(1, (INT)FieldGet(1))
    Xunit.Assert.Equal("before", AllTrim((STRING)FieldGet(2)))
    Xunit.Assert.Equal("original memo", (STRING)FieldGet(3))
    Xunit.Assert.True(DbSetOrder("txn_id"))
    Xunit.Assert.True(DbSeek(1))
    Xunit.Assert.False(DbSeek(12))
    Xunit.Assert.False(File.Exists(databasePath + ".xsharp-txn"))
    RETURN

FUNCTION TestModifiedRecordLocksLastUntilOuterCompletion() AS VOID
    LOCAL databasePath AS STRING
    LOCAL tablePath AS STRING
    LOCAL area AS XSharp.RDD.DBFVFP
    databasePath := System.IO.Path.Combine(SetDefault(), "txn_locks.dbc")
    tablePath := CreateDbcTransactionTestTable(databasePath)
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "txn_rows", TRUE, FALSE))
    DbGoTop()
    area := GetCurrentDbcTestArea()

    BEGIN TRANSACTION
    Xunit.Assert.True(RLock())
    Xunit.Assert.True(GetTestDbfLocks(area):Contains(area:RecNo), "RLock should acquire the current record")
    FieldPut(2, "locked")
    DbCommit()
    Xunit.Assert.True(DbUnLock(), "UnLock should not release a modified transaction record")
    Xunit.Assert.True(GetTestDbfLocks(area):Contains(area:RecNo))
    END TRANSACTION
    Xunit.Assert.False(GetTestDbfLocks(area):Contains(area:RecNo))
    RETURN

FUNCTION TestClosingATransactionWorkareaRollsBack() AS VOID
    LOCAL databasePath AS STRING
    LOCAL tablePath AS STRING
    databasePath := System.IO.Path.Combine(SetDefault(), "txn_close.dbc")
    tablePath := CreateDbcTransactionTestTable(databasePath)
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "txn_rows", FALSE, FALSE))
    DbGoTop()
    BEGIN TRANSACTION
    FieldPut(1, 8)
    FieldPut(2, "closing")
    DbCommit()
    Xunit.Assert.Equal(1, TxnLevel())
    USE IN txn_rows
    Xunit.Assert.Equal(0, TxnLevel())
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "txn_rows", FALSE, FALSE))
    DbGoTop()
    Xunit.Assert.Equal(1, (INT)FieldGet(1))
    Xunit.Assert.Equal("before", AllTrim((STRING)FieldGet(2)))
    Xunit.Assert.False(File.Exists(databasePath + ".xsharp-txn"))
    RETURN

FUNCTION TestFreeTableWritesRemainOutsideTransactions() AS VOID
    CREATE TABLE txn_free FREE (id I, label C(20))
    INSERT INTO txn_free VALUES (1, "before")
    DbCommit()
    BEGIN TRANSACTION
    FieldPut(1, 2)
    FieldPut(2, "outside")
    DbCommit()
    ROLLBACK
    Xunit.Assert.Equal(0, TxnLevel())
    DbGoTop()
    Xunit.Assert.Equal(2, (INT)FieldGet(1))
    Xunit.Assert.Equal("outside", AllTrim((STRING)FieldGet(2)))
    USE IN txn_free
    RETURN

FUNCTION TestDbcWriteTransactionLifo() AS VOID
    LOCAL databasePath AS STRING
    LOCAL tablePath AS STRING
    LOCAL transaction AS OBJECT
    LOCAL nested AS OBJECT
    LOCAL rejectedOutOfOrderCompletion := FALSE AS LOGIC
    databasePath := System.IO.Path.Combine(SetDefault(), "txn_lifo.dbc")
    tablePath := CreateDbcTransactionTestTable(databasePath)
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "txn_rows", FALSE, FALSE))
    DbGoTop()
    transaction := BeginTestDbcWriteTransaction(databasePath)
    nested := BeginNestedTestDbcWriteTransaction(transaction)
    TRY
        TRY
            CompleteTestDbcWriteTransaction(transaction, "Commit")
        CATCH
            rejectedOutOfOrderCompletion := TRUE
        END TRY
        Xunit.Assert.True(rejectedOutOfOrderCompletion, "The outer scope must remain active until nested scopes complete")
        CompleteTestDbcWriteTransaction(nested, "Rollback")
        nested := NULL
        CompleteTestDbcWriteTransaction(transaction, "Commit")
        transaction := NULL
        DbGoTop()
        Xunit.Assert.Equal(1, (INT)FieldGet(1))
        Xunit.Assert.False(File.Exists(databasePath + ".xsharp-txn"))
    FINALLY
        IF nested != NULL
            CompleteTestDbcWriteTransaction(nested, "Rollback")
        ENDIF
        IF transaction != NULL
            CompleteTestDbcWriteTransaction(transaction, "Rollback")
        ENDIF
    END TRY
    RETURN

FUNCTION TestDbcWriteTransactionCrashRecovery(rejectOutsideParticipant AS LOGIC) AS VOID
    LOCAL databasePath AS STRING
    LOCAL tablePath AS STRING
    LOCAL sentinelPath AS STRING
    LOCAL position AS INT64
    LOCAL oldBytes AS BYTE[]
    databasePath := System.IO.Path.Combine(SetDefault(), "txn_recovery.dbc")
    tablePath := CreateDbcTransactionTestTable(databasePath)
    CLOSE DATABASES

    LOCAL headerBytes := BYTE[]{2} AS BYTE[]
    BEGIN USING VAR tableStream := FileStream{tablePath, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
        tableStream:Position := 8
        Xunit.Assert.Equal(2, tableStream:Read(headerBytes, 0, headerBytes:Length))
        position := BitConverter.ToUInt16(headerBytes, 0) + 1
        oldBytes := BYTE[]{4}
        tableStream:Position := position
        Xunit.Assert.Equal(oldBytes:Length, tableStream:Read(oldBytes, 0, oldBytes:Length))
    END USING

    IF rejectOutsideParticipant
        sentinelPath := System.IO.Path.Combine(SetDefault(), "txn_sentinel.bin")
        File.WriteAllText(sentinelPath, "safe")
        oldBytes := Encoding.UTF8:GetBytes("safe")
        position := 0
    ENDIF
    WriteDbcWriteTransactionUndoJournal(databasePath, tablePath, position, oldBytes, rejectOutsideParticipant)

    IF rejectOutsideParticipant
        File.WriteAllText(sentinelPath, "evil")
        LOCAL openSucceeded := FALSE AS LOGIC
        TRY
            openSucceeded := DbUseArea(TRUE, "DBFVFP", tablePath, "txn_rows", FALSE, FALSE)
        CATCH
            openSucceeded := FALSE
        END TRY
        Xunit.Assert.False(openSucceeded, "Recovery must reject undo records for nonparticipant files")
        Xunit.Assert.Equal("evil", File.ReadAllText(sentinelPath))
        Xunit.Assert.True(File.Exists(databasePath + ".xsharp-txn"))
        RETURN
    ENDIF

    BEGIN USING VAR tableStream := FileStream{tablePath, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
        tableStream:Position := position
        VAR changed := BitConverter.GetBytes(99)
        tableStream:Write(changed, 0, changed:Length)
        tableStream:Flush(TRUE)
    END USING
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "txn_rows", FALSE, FALSE))
    DbGoTop()
    Xunit.Assert.Equal(1, (INT)FieldGet(1))
    Xunit.Assert.False(File.Exists(databasePath + ".xsharp-txn"))
    RETURN

FUNCTION CreateDbcTransactionTestTable(databasePath AS STRING, tableName := "txn_rows" AS STRING, ;
    createDatabase := TRUE AS LOGIC) AS STRING
    IF createDatabase
        Xunit.Assert.True(XSharp.RDD.Dbc.Create(databasePath))
    ENDIF
    Xunit.Assert.True(XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE))
    XSharp.RDD.Dbc.Select(System.IO.Path.GetFileNameWithoutExtension(databasePath))
    CREATE TABLE &tableName (id I, label C(20), notes M)
    INDEX ON id TAG txn_id
    INSERT INTO &tableName VALUES (1, "before", "original memo")
    DbCommit()
    LOCAL tablePath := (STRING)DbInfo(DBI_FULLPATH) AS STRING
    USE IN &tableName
    CLOSE DATABASES
    RETURN tablePath

FUNCTION BeginTestDbcWriteTransaction(databasePath AS STRING) AS OBJECT
    LOCAL area := (XSharp.RDD.DBFVFP)RuntimeState.Workareas:GetRDD(Select()) AS XSharp.RDD.DBFVFP
    LOCAL transactionType := area:GetType():Assembly:GetType("XSharp.RDD.DbcWriteTransaction", TRUE) AS Type
    LOCAL flags := BindingFlags.Instance | BindingFlags.NonPublic | BindingFlags.Public AS BindingFlags
    LOCAL beginMethod := transactionType:GetMethod("Begin", flags) AS MethodInfo
    IF beginMethod == NULL
        THROW Exception{"Could not locate the internal DBC transaction entry point."}
    ENDIF
    LOCAL coordinator := Activator.CreateInstance(transactionType, TRUE) AS OBJECT
    RETURN beginMethod:Invoke(coordinator, <OBJECT>{databasePath, <XSharp.RDD.IRdd>{area}})

FUNCTION BeginNestedTestDbcWriteTransaction(transaction AS OBJECT) AS OBJECT
    LOCAL flags := BindingFlags.Instance | BindingFlags.NonPublic | BindingFlags.Public AS BindingFlags
    LOCAL beginMethod := transaction:GetType():GetMethod("BeginNested", flags) AS MethodInfo
    IF beginMethod == NULL
        THROW Exception{"Could not locate the nested DBC transaction entry point."}
    ENDIF
    RETURN beginMethod:Invoke(transaction, Array.Empty<OBJECT>())


FUNCTION CompleteTestDbcWriteTransaction(transaction AS OBJECT, methodName AS STRING) AS VOID
    LOCAL flags := BindingFlags.Instance | BindingFlags.NonPublic | BindingFlags.Public AS BindingFlags
    LOCAL methodInfo := transaction:GetType():GetMethod(methodName, flags) AS MethodInfo
    IF methodInfo == NULL
        THROW Exception{"Could not locate the DBC transaction method: " + methodName}
    ENDIF
    methodInfo:Invoke(transaction, Array.Empty<OBJECT>())
    RETURN

FUNCTION GetCurrentDbcTestArea() AS XSharp.RDD.DBFVFP
    RETURN (XSharp.RDD.DBFVFP)RuntimeState.Workareas:GetRDD(Select())

FUNCTION GetTestDbfAreaStream(area AS XSharp.RDD.DBFVFP) AS FileStream
    RETURN (FileStream)GetTestDbfField(area, "_oStream")

FUNCTION GetTestDbfLocks(area AS XSharp.RDD.DBFVFP) AS List<DWORD>
    RETURN (List<DWORD>)GetTestDbfField(area, "_Locks")

FUNCTION GetTestDbfField(area AS XSharp.RDD.DBFVFP, fieldName AS STRING) AS OBJECT
    LOCAL type AS Type
    LOCAL flags := BindingFlags.Instance | BindingFlags.NonPublic | BindingFlags.DeclaredOnly AS BindingFlags
    type := area:GetType()
    WHILE type != NULL
        LOCAL fieldInfo := type:GetField(fieldName, flags) AS FieldInfo
        IF fieldInfo != NULL
            RETURN fieldInfo:GetValue(area)
        ENDIF
        type := type:BaseType
    END WHILE
    THROW Exception{"Could not locate the DBFVFP test field: " + fieldName}

FUNCTION GetTestDbfFirstRecordIdOffset(area AS XSharp.RDD.DBFVFP) AS INT64
    LOCAL headerBytes := BYTE[]{2} AS BYTE[]
    LOCAL stream := GetTestDbfAreaStream(area) AS FileStream
    LOCAL savedPosition := stream:Position AS INT64
    TRY
        stream:Position := 8
        stream:Read(headerBytes, 0, headerBytes:Length)
    FINALLY
        stream:Position := savedPosition
    END TRY
    RETURN BitConverter.ToUInt16(headerBytes, 0) + 1

FUNCTION GetTestDbfFirstRecordOffset(area AS XSharp.RDD.DBFVFP) AS INT64
    RETURN GetTestDbfFirstRecordIdOffset(area) - 1

FUNCTION ReadDbfFirstRecordId(area AS XSharp.RDD.DBFVFP) AS INT
    LOCAL bytes := BYTE[]{4} AS BYTE[]
    LOCAL stream := GetTestDbfAreaStream(area) AS FileStream
    LOCAL savedPosition := stream:Position AS INT64
    TRY
        stream:Position := GetTestDbfFirstRecordIdOffset(area)
        stream:Read(bytes, 0, bytes:Length)
    FINALLY
        stream:Position := savedPosition
    END TRY
    RETURN BitConverter.ToInt32(bytes, 0)

FUNCTION TestDbcJournalContainsUndo(databasePath AS STRING, targetPath AS STRING, ;
    targetPosition AS INT64, expectedBytes AS BYTE[]) AS LOGIC
    VAR journalPath := databasePath + ".xsharp-txn"
    VAR stream := FileStream{journalPath, FileMode.Open, FileAccess.Read, FileShare.ReadWrite}
    TRY
        VAR reader := BinaryReader{stream, Encoding.UTF8, TRUE}
        reader:ReadBytes(8)
        reader:ReadInt32()
        reader:ReadString()
        VAR participantCount := reader:ReadInt32()
        FOR VAR index := 1 TO participantCount
            reader:ReadString()
            reader:ReadBoolean()
            reader:ReadInt64()
        NEXT
        WHILE stream:Position < stream:Length
            VAR frameLength := reader:ReadInt32()
            VAR payload := reader:ReadBytes(frameLength)
            reader:ReadUInt32()
            VAR payloadReader := BinaryReader{MemoryStream{payload}, Encoding.UTF8}
            IF payloadReader:ReadByte() == 1
                VAR undoPath := payloadReader:ReadString()
                VAR position := payloadReader:ReadInt64()
                payloadReader:ReadInt64()
                VAR byteCount := payloadReader:ReadInt32()
                VAR bytes := payloadReader:ReadBytes(byteCount)
                IF String.Equals(Path.GetFullPath(undoPath), Path.GetFullPath(targetPath), StringComparison.OrdinalIgnoreCase) .AND. ;
                    position == targetPosition .AND. bytes:Length >= expectedBytes:Length .AND. ;
                    bytes:Take(expectedBytes:Length):SequenceEqual(expectedBytes)
                    payloadReader:Dispose()
                    reader:Dispose()
                    RETURN TRUE
                ENDIF
            ENDIF
            payloadReader:Dispose()
        END WHILE
        reader:Dispose()
    FINALLY
        stream:Dispose()
    END TRY
    RETURN FALSE

FUNCTION WriteDbcWriteTransactionUndoJournal(databasePath AS STRING, participantPath AS STRING, ;
    position AS INT64, oldBytes AS BYTE[], rejectOutsideParticipant AS LOGIC) AS VOID
    LOCAL areaPath := participantPath AS STRING
    IF rejectOutsideParticipant
        areaPath := System.IO.Path.Combine(SetDefault(), "txn_sentinel.bin")
    ENDIF
    LOCAL transactionType := typeof(XSharp.RDD.DBFVFP):Assembly:GetType("XSharp.RDD.DbcWriteTransaction", TRUE) AS Type
    LOCAL flags := BindingFlags.Static | BindingFlags.NonPublic AS BindingFlags
    LOCAL createHeader := transactionType:GetMethod("CreateHeader", flags) AS MethodInfo
    LOCAL appendFrame := transactionType:GetMethod("AppendFrame", flags) AS MethodInfo
    LOCAL journalPath := databasePath + ".xsharp-txn" AS STRING
    LOCAL fileStream := FileStream{participantPath, FileMode.Open, FileAccess.Read, FileShare.ReadWrite} AS FileStream
    LOCAL journalStream := FileStream{journalPath, FileMode.CreateNew, FileAccess.ReadWrite, FileShare.None} AS FileStream
    TRY
        LOCAL participants := List<KeyValuePair<STRING,INT64>>{} AS List<KeyValuePair<STRING,INT64>>
        participants:Add(KeyValuePair<STRING,INT64>{System.IO.Path.GetFullPath(participantPath), fileStream:Length})
        createHeader:Invoke(NULL, <OBJECT>{journalStream, System.IO.Path.GetFullPath(databasePath), participants})

        LOCAL payloadStream := MemoryStream{} AS MemoryStream
        LOCAL writer := BinaryWriter{payloadStream, Encoding.UTF8, TRUE} AS BinaryWriter
        writer:Write((BYTE)1)
        writer:Write(System.IO.Path.GetFullPath(areaPath))
        writer:Write(position)
        writer:Write(fileStream:Length)
        writer:Write(oldBytes:Length)
        writer:Write(oldBytes)
        writer:Flush()
        appendFrame:Invoke(NULL, <OBJECT>{journalStream, payloadStream:ToArray()})
        writer:Dispose()
        payloadStream:Dispose()
    FINALLY
        fileStream:Dispose()
        journalStream:Dispose()
    END TRY
    RETURN
