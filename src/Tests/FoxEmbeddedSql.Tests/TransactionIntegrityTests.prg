USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.RDD
USING XSharp.RDD.Enums
USING Xunit
USING XunitAssert := Xunit.Assert

#include "..\..\Common\FoxProSql.xh"

BEGIN NAMESPACE FoxEmbeddedSql.Tests


    INTERNAL SEALED CLASS TransactionFault IMPLEMENTS IDisposable
        PRIVATE INITONLY _operation AS STRING
        PRIVATE INITONLY _path AS STRING
        PRIVATE _remaining AS INT
        PRIVATE _skip AS INT

        INTERNAL CONSTRUCTOR(operation AS STRING, path := "" AS STRING, times := 1 AS INT, skip := 0 AS INT)
            SELF:_operation := operation
            SELF:_path := path
            SELF:_remaining := times
            SELF:_skip := skip
            Install({op, fileName => SELF:Check(op, fileName)})

        INTERNAL STATIC METHOD Install(callback AS Action<STRING, STRING>) AS VOID
            VAR journal := TYPEOF(DBFVFP):Assembly:GetType("XSharp.RDD.DbCommitJournal", TRUE)
            VAR hook := journal:GetMethod("SetStorageFault", System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Static)
            hook:Invoke(NULL, <OBJECT>{callback})
            RETURN

        PRIVATE METHOD Check(op AS STRING, fileName AS STRING) AS VOID
            IF op == SELF:_operation .AND. fileName:IndexOf(SELF:_path, StringComparison.OrdinalIgnoreCase) >= 0
                IF SELF:_skip > 0
                    SELF:_skip -= 1
                ELSEIF SELF:_remaining > 0
                    SELF:_remaining -= 1
                    THROW IOException{"Injected " + op + " failure for " + fileName}
                ENDIF
            ENDIF
            RETURN

        PUBLIC METHOD Dispose() AS VOID
            Install(NULL)
            RETURN
    END CLASS

    PUBLIC CLASS TransactionIntegrityTests
        INTERNAL STATIC METHOD RunStorageModes(work AS Action, disabled AS LOGIC) AS VOID
            RunInEmbeddedSqlScope(work, disabled)
            RunInEmbeddedSqlScope({ =>
                DbTransactionManager.TransactionDurability := TRUE
                TRY
                    work:Invoke()
                    XunitAssert.Empty(Directory.GetFiles(Environment.CurrentDirectory, "*.xs-pending*", SearchOption.AllDirectories))
                FINALLY
                    DbTransactionManager.RollbackAll()
                    DbTransactionManager.TransactionDurability := FALSE
                END TRY
            }, disabled)
            RETURN

        [Fact];
        PUBLIC METHOD DurabilityIsSessionScoped() AS VOID
            RunInEmbeddedSqlScope({ =>
                XunitAssert.False(DbTransactionManager.TransactionDurability)
                SET TRANSACTION DURABILITY ON
                TRY
                    XunitAssert.True(DbTransactionManager.TransactionDurability)
                    VAR previous := RuntimeState.DataSession
                    TRY
                        RuntimeState.SetDataSession(DataSession{"durability"})
                        XunitAssert.False(DbTransactionManager.TransactionDurability)
                    FINALLY
                        RuntimeState.SetDataSession(previous)
                    END TRY
                    BEGIN TRANSACTION
                    XunitAssert.Throws<InvalidOperationException>({ => DbTransactionManager.TransactionDurability := FALSE })
                    XunitAssert.Throws<InvalidOperationException>({ => DbTransactionManager.RecoverTable("missing.dbf") })
                    END TRANSACTION
                FINALLY
                    DbTransactionManager.RollbackAll()
                    SET TRANSACTION DURABILITY OFF
                END TRY
                XunitAssert.False(DbTransactionManager.TransactionDurability)
            }, FALSE)
            RETURN

        INTERNAL STATIC METHOD Probe(callback AS Action<STRING>) AS VOID
            VAR durable := TYPEOF(DbTransactionManager):Assembly:GetType("XSharp.RDD.DurableUndo", TRUE)
            VAR methodInfo := durable:GetMethod("SetProbe", System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Static)
            methodInfo:Invoke(NULL, <OBJECT>{callback})
            RETURN

        [Theory, InlineData("decision", FALSE), InlineData("Committed.1", TRUE), InlineData("Committed.flushed", TRUE)];
        PUBLIC METHOD DurableResolve(point AS STRING, published AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRows()
                DbTransactionManager.TransactionDurability := TRUE
                TRY
                    XunitAssert.Throws<InvalidOperationException>({ => DbTransactionManager.ResolvePendingCommit() })
                    BEGIN TRANSACTION
                        UPDATE fault_rows SET id = 2, note = "replacement" WHERE id = 1
                    Probe({step =>
                        IF step == point .OR. step == "resolve"
                            THROW IOException{"Injected failure at " + step}
                        ENDIF
                    })
                    XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.EndTransaction() })
                    XunitAssert.True(DbTransactionManager.DecisionPending)
                    XunitAssert.Equal(DbTransactionOutcome.RecoveryPending, DbTransactionManager.LastOutcome)
                    XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.Rollback() })
                    XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.RollbackAll() })
                    XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.BeginTransaction() })
                    XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.ResolvePendingCommit() })
                    XunitAssert.Equal(1, TxnLevel())
                    XunitAssert.True(File.Exists("fault_rows.dbf.xs-pending"))
                    Probe(NULL)
                    VAR outcome := DbTransactionManager.ResolvePendingCommit()
                    XunitAssert.Equal(IIF(published, DbTransactionOutcome.Committed, DbTransactionOutcome.RolledBack), outcome)
                    XunitAssert.False(DbTransactionManager.DecisionPending)
                    XunitAssert.Equal(0, TxnLevel())
                    XunitAssert.True(Seek(IIF(published, 2, 1), "fault_rows", "id"))
                    XunitAssert.Equal(IIF(published, "replacement", "original"), (STRING)FieldGet(2))
                    XunitAssert.Throws<InvalidOperationException>({ => DbTransactionManager.ResolvePendingCommit() })
                FINALLY
                    Probe(NULL)
                    IF DbTransactionManager.DecisionPending
                        DbTransactionManager.ResolvePendingCommit()
                    ENDIF
                    DbTransactionManager.RollbackAll()
                    DbTransactionManager.TransactionDurability := FALSE
                END TRY
            }, FALSE)
            RETURN

        [Theory, InlineData("marker.deleted", TRUE), InlineData("truncate", TRUE), InlineData("cleanup", FALSE)];
        PUBLIC METHOD DurableCleanup(point AS STRING, published AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRows()
                DbTransactionManager.TransactionDurability := TRUE
                TRY
                    BEGIN TRANSACTION
                        UPDATE fault_rows SET id = 2 WHERE id = 1
                    Probe({step =>
                        IF step == point .OR. (!published .AND. step == "decision")
                            THROW IOException{"Injected failure at " + step}
                        ENDIF
                    })
                    XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.EndTransaction() })
                    VAR outcome := IIF(published, DbTransactionOutcome.Committed, DbTransactionOutcome.RolledBack)
                    XunitAssert.Equal(outcome, DbTransactionManager.LastOutcome)
                    XunitAssert.Equal(0, TxnLevel())
                    XunitAssert.True(DbTransactionManager.CleanupPending)
                    Probe({step =>
                        THROW IOException{"Blocked cleanup " + step}
                    })
                    XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.RetryCleanup() })
                    Probe(NULL)
                    DbTransactionManager.RetryCleanup()
                    DbTransactionManager.RetryCleanup()
                    XunitAssert.False(DbTransactionManager.CleanupPending)
                    XunitAssert.Equal(outcome, DbTransactionManager.LastOutcome)
                    XunitAssert.True(Seek(IIF(published, 2, 1), "fault_rows", "id"))
                    XunitAssert.False(File.Exists("fault_rows.dbf.xs-pending"))
                FINALLY
                    Probe(NULL)
                    DbTransactionManager.RetryCleanup()
                    DbTransactionManager.RollbackAll()
                    DbTransactionManager.TransactionDurability := FALSE
                END TRY
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD DurableJournalFaults() AS VOID
            VAR extended := Environment.GetEnvironmentVariable("XSHARP_TXN_STRESS") == "1"
            FOREACH VAR stage IN <STRING>{"prepare.write", "prepare.flush", "prepare.0", "prepare.1", "coordinator.moved", ;
                    "initialize", "append", "append.checksum", "marker.staged", "marker.created", "seal", "data.flushed", ;
                    "Preparing.0", "Preparing.1", "Preparing.2", "Publishing.0", "Publishing.1", "Publishing.2", "Publishing.flushed"}
                VAR point := stage
                IF !extended .AND. (point:StartsWith("Preparing.") .OR. point:StartsWith("Publishing."))
                    LOOP
                ENDIF
                RunInEmbeddedSqlScope({ =>
                    CreateRows()
                    DbTransactionManager.TransactionDurability := TRUE
                    TRY
                        BEGIN TRANSACTION
                            UPDATE fault_rows SET id = 2 WHERE id = 1
                        Probe({step =>
                            IF step == point
                                THROW IOException{"Injected failure " + point}
                            ENDIF
                        })
                        XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.EndTransaction() })
                        Probe(NULL)
                        XunitAssert.Equal(DbTransactionOutcome.RolledBack, DbTransactionManager.LastOutcome)
                        XunitAssert.True(Seek(1, "fault_rows", "id"))
                        XunitAssert.False(File.Exists("fault_rows.dbf.xs-pending"))
                        XunitAssert.Empty(DbTransactionManager.InspectJournalArtifacts(Environment.CurrentDirectory))
                    FINALLY
                        Probe(NULL)
                        DbTransactionManager.RetryCleanup()
                        DbTransactionManager.RollbackAll()
                        DbTransactionManager.TransactionDurability := FALSE
                    END TRY
                }, FALSE)
            NEXT
            RETURN

        PRIVATE STATIC METHOD CreateRows() AS STRING
            CREATE TABLE fault_rows FREE (id I, note M)
            INDEX ON id TAG id CANDIDATE
            INSERT INTO fault_rows VALUES (1, "original")
            VAR path := (STRING)DbInfo(DBI_FULLPATH)
            DbCloseArea()
            XunitAssert.True(DbUseArea(TRUE, "DBFVFP", path, "fault_rows", TRUE, FALSE))
            XunitAssert.True(MakeTransactable())
            RETURN path

        [Theory, InlineData(TRUE, TRUE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE), InlineData(FALSE, FALSE)];
        PUBLIC METHOD ExplicitLocksSurviveCommitAndRestoreOnRollback(publish AS LOGIC, beforeBegin AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRows()
                FOR VAR mode := 1 TO 2
                    DbGoTo(1)
                    IF !beforeBegin
                        BEGIN TRANSACTION
                    ENDIF
                    IF mode == 1
                        XunitAssert.True(DbRLock())
                    ELSE
                        XunitAssert.True(Flock())
                    ENDIF
                    IF beforeBegin
                        BEGIN TRANSACTION
                    ENDIF
                    FieldPut(2, "modified")
                    DbCommit()
                    IF publish
                        END TRANSACTION
                    ELSE
                        ROLLBACK
                    ENDIF
                    IF mode == 1
                        XunitAssert.Equal(IIF(beforeBegin .OR. publish, 1, 0), (INT)ALen(DbRLockList()))
                    ELSE
                        XunitAssert.Equal(beforeBegin .OR. publish, IsFLocked())
                    ENDIF
                    DbUnlock()
                NEXT
            }, FALSE)
            RETURN

        [Theory, InlineData("capture"), InlineData("record"), InlineData("header"), InlineData("eof"), ;
            InlineData("dbf.flush"), InlineData("memo.flush"), InlineData("cdx.pages"), InlineData("cdx.root"), InlineData("cdx.flush")];
        PUBLIC METHOD InterruptedPublicationPreservesPhysicalState(operation AS STRING) AS VOID
            RunStorageModes({ =>
                VAR path := CreateRows()
                VAR originalSize := FileInfo{path}:Length
                BEGIN TRANSACTION
                    UPDATE fault_rows SET id = 2, note = "replacement" WHERE id = 1
                    INSERT INTO fault_rows VALUES (3, "inserted")
                USING VAR fault := TransactionFault{operation}
                XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.EndTransaction() })
                XunitAssert.Equal(DbTransactionOutcome.RolledBack, DbTransactionManager.LastOutcome)
                XunitAssert.False(DbTransactionManager.CleanupPending)
                XunitAssert.Equal(0, TxnLevel())
                CLOSE TABLES
                XunitAssert.Equal(originalSize, FileInfo{path}:Length)
                XunitAssert.Equal(1, BitConverter.ToInt32(File.ReadAllBytes(path), 4))
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", path, "verify_rows", FALSE, FALSE))
                XunitAssert.False(Seek(3, "verify_rows", "id"))
                XunitAssert.False(Seek(2, "verify_rows", "id"))
                XunitAssert.True(Seek(1, "verify_rows", "id"))
                XunitAssert.Equal("original", (STRING)FieldGet(2))
                XunitAssert.False(Deleted())
                XunitAssert.True(OrdListRebuild())
                XunitAssert.True(Seek(1, "verify_rows", "id"))
            }, FALSE)
            RETURN

        [Theory, InlineData("spool"), InlineData("cdx.replace"), InlineData("cdx.root")];
        PUBLIC METHOD RebuildFailureRestoresOriginalIndex(operation AS STRING) AS VOID
            RunStorageModes({ =>
                CREATE TABLE rebuild_fault FREE (id I)
                INDEX ON id TAG id
                INSERT INTO rebuild_fault VALUES (1)
                VAR path := (STRING)DbInfo(DBI_FULLPATH)
                XunitAssert.True(MakeTransactable())
                BEGIN TRANSACTION
                    UPDATE rebuild_fault SET id = 2 WHERE id = 1
                    XunitAssert.True(OrdListRebuild())
                USING VAR fault := TransactionFault{operation}
                XunitAssert.ThrowsAny<IOException>({ => DbTransactionManager.EndTransaction() })
                XunitAssert.Equal(DbTransactionOutcome.RolledBack, DbTransactionManager.LastOutcome)
                DbCloseArea()
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", path, "verify_rows", FALSE, FALSE))
                XunitAssert.True(Seek(1, "verify_rows", "id"))
                XunitAssert.False(Seek(2, "verify_rows", "id"))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD FailedTruncationRemainsRecoverable() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR path := CreateRows()
                VAR originalSize := FileInfo{path}:Length
                BEGIN TRANSACTION
                    INSERT INTO fault_rows VALUES (2, "extra")
                TransactionFault.Install({operation, fileName =>
                    IF operation == "dbf.flush" .OR. operation == "truncate"
                        THROW IOException{operation + " failed for " + fileName}
                    ENDIF
                })
                TRY
                    XunitAssert.ThrowsAny<AggregateException>({ => DbTransactionManager.EndTransaction() })
                    XunitAssert.Equal(DbTransactionOutcome.RecoveryPending, DbTransactionManager.LastOutcome)
                    XunitAssert.ThrowsAny<AggregateException>({ => DbTransactionManager.Rollback() })
                    XunitAssert.Equal(1, TxnLevel())
                FINALLY
                    TransactionFault.Install(NULL)
                END TRY
                ROLLBACK
                XunitAssert.Equal(originalSize, FileInfo{path}:Length)
                XunitAssert.Equal(1, (INT)RecCount())
                XunitAssert.False(Seek(2, "fault_rows", "id"))
            }, FALSE)
            RETURN

        [Theory, InlineData("unlock.record"), InlineData("unlock.header"), InlineData("unlock.cdx"), ;
            InlineData("close"), InlineData("memo.delete"), InlineData("unlock.file")];
        PUBLIC METHOD CleanupRetryNeverRepeatsPublication(operation AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR path := CreateRows()
                BEGIN TRANSACTION
                    DbGoTo(1)
                    IF operation == "unlock.file"
                        XunitAssert.True(Flock())
                    ELSE
                        XunitAssert.True(DbRLock())
                    ENDIF
                    FieldPut(2, "saved")
                    DbUnlock()
                    IF operation != "unlock.file" .AND. operation != "unlock.record"
                        INSERT INTO fault_rows VALUES (2, "two")
                    ENDIF
                    IF operation == "close"
                        XunitAssert.True(DbCloseArea("fault_rows"))
                    ENDIF
                USING VAR fault := TransactionFault{operation, "", 2}
                XunitAssert.ThrowsAny<AggregateException>({ => DbTransactionManager.EndTransaction() })
                XunitAssert.Equal(DbTransactionOutcome.Committed, DbTransactionManager.LastOutcome)
                XunitAssert.Equal(0, TxnLevel())
                XunitAssert.True(DbTransactionManager.CleanupPending)
                XunitAssert.ThrowsAny<AggregateException>({ => DbTransactionManager.BeginTransaction() })
                XunitAssert.True(DbTransactionManager.CleanupPending)
                DbTransactionManager.RetryCleanup()
                DbTransactionManager.RetryCleanup()
                XunitAssert.False(DbTransactionManager.CleanupPending)
                CLOSE TABLES
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", path, "verify_rows", FALSE, FALSE))
                XunitAssert.Equal(IIF(operation == "unlock.file" .OR. operation == "unlock.record", 1, 2), (INT)RecCount())
                XunitAssert.True(Seek(1, "verify_rows", "id"))
                XunitAssert.Equal("saved", (STRING)FieldGet(2))
            }, FALSE)
            RETURN

        [Theory, InlineData("undo"), InlineData("memo.delete")];
        PUBLIC METHOD NestedRollbackSeparatesRestorationAndCleanup(operation AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR path := CreateRows()
                BEGIN TRANSACTION
                    UPDATE fault_rows SET id = 2, note = "outer" WHERE id = 1
                    BEGIN TRANSACTION
                        UPDATE fault_rows SET id = 3, note = "inner" WHERE id = 2
                        INSERT INTO fault_rows VALUES (4, "extra")
                    USING VAR fault := TransactionFault{operation}
                    XunitAssert.ThrowsAny<AggregateException>({ => DbTransactionManager.Rollback() })
                    IF operation == "undo"
                        XunitAssert.Equal(2, TxnLevel())
                        XunitAssert.Equal(DbTransactionOutcome.RecoveryPending, DbTransactionManager.LastOutcome)
                        XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.EndTransaction() })
                        ROLLBACK
                    ELSE
                        XunitAssert.Equal(1, TxnLevel())
                        XunitAssert.True(DbTransactionManager.CleanupPending)
                        DbTransactionManager.RetryCleanup()
                    ENDIF
                    XunitAssert.True(Seek(2, "fault_rows", "id"))
                    XunitAssert.Equal("outer", (STRING)FieldGet(2))
                END TRANSACTION
                CLOSE TABLES
                DbUseArea(TRUE, "DBFVFP", path, "verify_rows", FALSE, FALSE)
                XunitAssert.Equal(1, (INT)RecCount())
                XunitAssert.True(Seek(2, "verify_rows", "id"))
                XunitAssert.Equal("outer", (STRING)FieldGet(2))
            }, FALSE)
            RETURN
    END CLASS

END NAMESPACE
