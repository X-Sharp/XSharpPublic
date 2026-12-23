//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.TestSupport
USING System
USING System.IO
USING System.Transactions
USING System.Threading
USING XSharp.RDD
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests
    PUBLIC CLASS SqlTransactionScopeTests
        PRIVATE STATIC METHOD BeginAmbient() AS TransactionScope
            VAR options := TransactionOptions{} { IsolationLevel := IsolationLevel.ReadCommitted }
            RETURN TransactionScope{TransactionScopeOption.Required, options}

        [Theory, InlineData(FALSE, FALSE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD EnlistmentSpansDatabasesAndHonorsParticipation(publish AS LOGIC, durable AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE DATABASE accounts_db
                CREATE TABLE accounts (id I, balance I, note M)
                INDEX ON id TAG byid CANDIDATE
                INSERT INTO accounts VALUES (1, 100, "original")
                INSERT INTO accounts VALUES (2, 200, "second")
                CREATE DATABASE ledger_db
                CREATE TABLE ledger (id I, balance I)
                CREATE TABLE audit_log FREE (id I)
                CREATE CURSOR staged (id I)
                XunitAssert.True(MakeTransactable("staged"))
                XunitAssert.True(IsTransactable("accounts"))
                XunitAssert.True(IsTransactable("ledger"))
                XunitAssert.False(IsTransactable("audit_log"))
                DbTransactionManager.TransactionDurability := durable
                TRY
                    BEGIN USING VAR root := BeginAmbient()
                        DbTransactionManager.EnlistTransaction(Transaction.Current)
                        UPDATE accounts SET id = 3, balance = balance - 10, note = "replacement" WHERE id = 1
                        XunitAssert.Equal(1, (INT)_TALLY)
                        DELETE FROM accounts WHERE id = 2
                        XunitAssert.Equal(1, (INT)_TALLY)
                        BEGIN USING VAR child := BeginAmbient()
                            DbTransactionManager.EnlistTransaction(Transaction.Current)
                            INSERT INTO ledger SELECT id, balance FROM accounts WHERE id = 3
                            XunitAssert.Equal(1, (INT)RuntimeState.Tally)
                            INSERT INTO staged VALUES (2)
                            INSERT INTO audit_log VALUES (4)
                            child:Complete()
                        END USING
                        XunitAssert.Equal(1, TxnLevel())
                        SELECT id, balance FROM ledger INTO CURSOR ledger_check
                        VerifyTable(1, "Read staged inserts", TRUE, {{3, 90}})
                        IF publish
                            root:Complete()
                        ENDIF
                    END USING
                    XunitAssert.Equal(0, TxnLevel())
                    XunitAssert.False(DbTransactionManager.IsEnlisted)
                    XunitAssert.Equal(IIF(publish, 1, 0), (INT)RecCount("ledger"))
                    XunitAssert.Equal(IIF(publish, 1, 0), (INT)RecCount("staged"))
                    XunitAssert.Equal(1, (INT)RecCount("audit_log"))
                    SetDeleted(FALSE)
                    SELECT id, balance, note, Deleted() AS gone FROM accounts ORDER BY id INTO CURSOR accounts_check
                    IF publish
                        VerifyTable(2, "Published rows", TRUE, {{2, 200, "second", TRUE}, {3, 90, "replacement", FALSE}})
                    ELSE
                        VerifyTable(2, "Restored rows", TRUE, {{1, 100, "original", FALSE}, {2, 200, "second", FALSE}})
                    ENDIF
                    XunitAssert.True(Seek(IIF(publish, 3, 1), "accounts", "byid"))
                    XunitAssert.False(Seek(IIF(publish, 1, 3), "accounts", "byid"))
                FINALLY
                    DbTransactionManager.TransactionDurability := FALSE
                END TRY
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD EnlistedUpdatesKeepSharedLocksUntilCompletion(publish AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE payments FREE (id I, amount I)
                INSERT INTO payments VALUES (1, 80)
                CLOSE TABLES
                VAR fileName := Path.Combine(SetDefault(), "payments.dbf")
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", fileName, "payments", TRUE, FALSE))
                XunitAssert.True(MakeTransactable("payments"))
                VAR observer := DataSession{"independent reader"}
                VAR owner := RuntimeState.SetDataSession(observer)
                TRY
                    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", fileName, "observed", TRUE, FALSE))
                    RuntimeState.SetDataSession(owner)
                    BEGIN USING VAR root := BeginAmbient()
                        DbTransactionManager.EnlistTransaction(Transaction.Current)
                        UPDATE payments SET amount = 100 WHERE id = 1
                        RuntimeState.SetDataSession(observer)
                        TRY
                            XunitAssert.False(DbTransactionManager.IsEnlisted)
                            DbGoTop()
                            XunitAssert.Equal(80, (INT)FieldGet(2))
                            XunitAssert.False(DbRLock(1))
                            RuntimeState.LastRddError := NULL
                        FINALLY
                            RuntimeState.SetDataSession(owner)
                        END TRY
                        IF publish
                            root:Complete()
                        ENDIF
                    END USING
                    RuntimeState.SetDataSession(observer)
                    DbGoTop()
                    XunitAssert.True(DbRLock(1))
                    XunitAssert.Equal(IIF(publish, 100, 80), (INT)FieldGet(2))
                    DbUnlock()
                FINALLY
                    DataSession.Close(observer)
                    RuntimeState.SetDataSession(owner)
                END TRY
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD TimeoutWhileStagingAnUpdate() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE timed_rows FREE (id I, note M)
                INSERT INTO timed_rows VALUES (1, "original")
                INSERT INTO timed_rows VALUES (2, "second")
                XunitAssert.True(MakeTransactable("timed_rows"))
                VAR options := TransactionOptions{} { IsolationLevel := IsolationLevel.ReadCommitted, Timeout := TimeSpan.FromSeconds(2) }
                LOCAL observed := FALSE AS LOGIC
                BEGIN USING VAR root := TransactionScope{TransactionScopeOption.Required, options}
                    VAR ambient := Transaction.Current
                    DbTransactionManager.EnlistTransaction(ambient)
                    TransactionFault.Install({ operation, fileName =>
                        IF operation == "stage.record" .AND. !observed
                            XunitAssert.True(SpinWait.SpinUntil({ => ambient:TransactionInformation:Status == TransactionStatus.Aborted }, 10000))
                            observed := DbTransactionManager.IsEnlisted .AND. TxnLevel() == 1
                        ENDIF
                    })
                    TRY
                        XunitAssert.ThrowsAny<Exception>({ =>
                            UPDATE timed_rows SET note = "uncommitted"
                        })
                    FINALLY
                        TransactionFault.Install(NULL)
                    END TRY
                    XunitAssert.True(observed)
                    XunitAssert.False(DbTransactionManager.IsEnlisted)
                    XunitAssert.Equal(DbTransactionOutcome.RolledBack, DbTransactionManager.LastOutcome)
                    XunitAssert.Throws<TransactionAbortedException>({ =>
                        INSERT INTO timed_rows VALUES (3, "too late")
                    })
                END USING
                SELECT id, note FROM timed_rows ORDER BY id INTO CURSOR after_timeout
                VerifyTable(2, "Timed-out statement", TRUE, {{1, "original"}, {2, "second"}})
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD UnenlistedAmbientScopeAndSuppression() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE explicit_only FREE (id I)
                XunitAssert.True(MakeTransactable("explicit_only"))
                BEGIN USING VAR first := BeginAmbient()
                    INSERT INTO explicit_only VALUES (1)
                END USING
                XunitAssert.Equal(1, (INT)RecCount("explicit_only"))
                BEGIN USING VAR root := BeginAmbient()
                    DbTransactionManager.EnlistTransaction(Transaction.Current)
                    BEGIN USING VAR hidden := TransactionScope{TransactionScopeOption.Suppress}
                        XunitAssert.ThrowsAny<Exception>({ =>
                            INSERT INTO explicit_only VALUES (2)
                        })
                        XunitAssert.ThrowsAny<Exception>({ =>
                            SELECT * FROM explicit_only INTO CURSOR hidden_rows
                        })
                    END USING
                    INSERT INTO explicit_only VALUES (3)
                    root:Complete()
                END USING
                SELECT id FROM explicit_only ORDER BY id INTO CURSOR final_rows
                VerifyTable(2, "Explicit enrollment", TRUE, {{1}, {3}})
            }, FALSE)
            RETURN
    END CLASS
END NAMESPACE
