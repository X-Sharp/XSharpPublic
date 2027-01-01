USING XSharp.TestSupport
USING System
USING System.IO
USING System.Reflection
USING XSharp.RDD
USING XSharp.RDD.Enums
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests

    [Xunit.Trait("Verification", "Durability")];
    PUBLIC CLASS DdlRecoveryTests
        PRIVATE STATIC METHOD Install(callback AS Action<STRING, STRING>) AS VOID
            VAR flags := BindingFlags.NonPublic | BindingFlags.Static
            VAR swap := Type.GetType("XSharp.Data.Sql.SqlTableFileSwap, XSharp.Data", TRUE)
            swap:GetField("Fault", flags):SetValue(NULL, callback)
            TYPEOF(DbcManager):GetField("CatalogFault", flags):SetValue(NULL, callback)
            RETURN

        PRIVATE STATIC METHOD PrepareRows(linked AS LOGIC) AS VOID
            IF linked
                VAR database := Path.Combine(SetDefault(), "ddltest.dbc")
                XunitAssert.True(Dbc.Create(database))
                XunitAssert.True(Dbc.Open(database, FALSE, FALSE, FALSE))
                Dbc.Select("ddltest")
                CREATE TABLE ddlrows (id I PRIMARY KEY, note M, qty I NULL)
            ELSE
                CREATE TABLE ddlrows FREE (id I, note M, qty I NULL)
                INDEX ON id TAG id CANDIDATE
            ENDIF
            INSERT INTO ddlrows VALUES (1, "original", NULL)
            INSERT INTO ddlrows VALUES (2, "second", 22)
            DELETE FROM ddlrows WHERE id = 2
            OrdSetFocus("id")
            DbGoTo(2)
            RETURN

        PRIVATE STATIC METHOD ExecuteChange(command AS STRING) AS VOID
            SWITCH command
            CASE "create"
                CREATE TABLE ddlrows FREE (other I UNIQUE, body M)
            CASE "alter"
                ALTER TABLE ddlrows ADD COLUMN extra I
            CASE "rename"
                ALTER TABLE ddlrows RENAME COLUMN qty TO amount
            CASE "default"
                ALTER TABLE ddlrows ALTER COLUMN qty SET DEFAULT 17
            CASE "combined"
                ALTER TABLE ddlrows ADD COLUMN parentid I DEFAULT id UNIQUE REFERENCES ddlrows
            CASE "candidate"
                ALTER TABLE ddlrows ADD UNIQUE id TAG idcopy
            CASE "drop"
                DROP TABLE ddlrows
            CASE "select"
                VAR safety := SetSafety()
                TRY
                    SetSafety(FALSE)
                    SELECT id FROM srcrows INTO TABLE ddlrows
                FINALLY
                    SetSafety(safety)
                END TRY
            END SWITCH
            RETURN

        PRIVATE STATIC METHOD Crash(spec AS STRING) AS VOID
            VAR signal := Guid.NewGuid():ToString("N")
            USING VAR resume := System.Threading.EventWaitHandle{FALSE, System.Threading.EventResetMode.ManualReset, signal + "go"}
            USING VAR worker := TransactionWorker{"ddl-" + spec, signal, spec == "restore-schema.snapshot"}
            XunitAssert.Equal(73, worker:Finish())
            RETURN

        [Theory, InlineData("alter.copy"), InlineData("alter.open")];
        PUBLIC METHOD ClosedAlterTarget(stepName AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(FALSE)
                DbCloseArea()
                CREATE CURSOR ddl_caller (id I)
                INSERT INTO ddl_caller VALUES (17)
                VAR caller := RuntimeState.Workareas:CurrentWorkarea
                TRY
                    Install({ op, fileName =>
                        IF op == stepName
                            THROW IOException{"Closed target " + op}
                        ENDIF
                    })
                    VAR failure := XunitAssert.ThrowsAny<Exception>({ => ExecuteChange("alter") })
                    XunitAssert.Contains("Closed target " + stepName, failure:ToString())
                FINALLY
                    Install(NULL)
                END TRY
                XunitAssert.Same(caller, RuntimeState.Workareas:CurrentWorkarea)
                XunitAssert.Equal(17, (INT)FieldGet(1))
                XunitAssert.False(Used("ddlrows"))
                XunitAssert.Empty(Directory.GetFiles(SetDefault(), "_SQL*"))
                ExecuteChange("alter")
                DbSelectArea("ddlrows")
                XunitAssert.Equal(4, (INT)FCount())
                XunitAssert.Equal(2, (INT)RecCount())
                XunitAssert.True(Seek(1, "ddlrows", "id"))
                XunitAssert.Equal("original", (STRING)FieldGet(2))
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD AlterPreservesStructuralIndexFlag(durable AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(FALSE)
                DbTransactionManager.TransactionDurability := durable
                TRY
                    ALTER TABLE ddlrows ADD COLUMN extra I
                    CLOSE TABLES
                    VAR target := Path.Combine(SetDefault(), "ddlrows.dbf")
                    VAR indexFile := Path.ChangeExtension(target, ".cdx")
                    XunitAssert.True(File.Exists(indexFile))
                    DbTableFileSwap.CheckCompanions(target)
                    DROP TABLE ddlrows
                    XunitAssert.False(File.Exists(indexFile))
                    XunitAssert.False(File.Exists(target))
                FINALLY
                    DbTransactionManager.TransactionDurability := FALSE
                END TRY
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD RetryBlockedSchemaRestoration() AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(FALSE)
                DbTransactionManager.TransactionDurability := TRUE
                TRY
                    TransactionFault.Probe({step =>
                        IF step == "decision" .OR. step == "schema.restore"
                            THROW IOException{"Blocked recovery " + step}
                        ENDIF
                    })
                    XunitAssert.ThrowsAny<Exception>({ => ExecuteChange("alter") })
                    XunitAssert.True(DbTransactionManager.CleanupPending)
                    XunitAssert.False(DbTransactionManager.DecisionPending)
                    XunitAssert.Equal(DbTransactionOutcome.RecoveryPending, DbTransactionManager.LastOutcome)
                    TransactionFault.Probe(NULL)
                    DbTransactionManager.RetryCleanup()
                    XunitAssert.Equal(DbTransactionOutcome.RolledBack, DbTransactionManager.LastOutcome)
                    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", "ddlrows.dbf", "ddlrows", TRUE, TRUE))
                    XunitAssert.Equal(3, (INT)FCount())
                FINALLY
                    TransactionFault.Probe(NULL)
                    DbTransactionManager.RetryCleanup()
                    DbTransactionManager.TransactionDurability := FALSE
                END TRY
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD ActivePreparation() AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(FALSE)
                CLOSE TABLES
                VAR target := Path.Combine(SetDefault(), "ddlrows.dbf")
                VAR signal := Guid.NewGuid():ToString("N")
                USING VAR resume := System.Threading.EventWaitHandle{FALSE, System.Threading.EventResetMode.ManualReset, signal + "go"}
                USING VAR worker := TransactionWorker{"ddl-alter-pause", signal}
                worker:WaitReady()
                TRY
                    VAR count := DbTransactionManager.InspectJournalArtifacts(SetDefault()):Count
                    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", target, "ddlrows", TRUE, TRUE))
                    XunitAssert.Equal(3, (INT)FCount())
                    DbCloseArea()
                    XunitAssert.ThrowsAny<IOException>({ => DbTransactionManager.RecoverTable(target) })
                    DbTransactionManager.TransactionDurability := TRUE
                    XunitAssert.ThrowsAny<Exception>({ => ExecuteChange("drop") })
                    XunitAssert.Equal(count, DbTransactionManager.InspectJournalArtifacts(SetDefault()):Count)
                FINALLY
                    resume:Set()
                    DbTransactionManager.TransactionDurability := FALSE
                END TRY
                XunitAssert.Equal(73, worker:Finish())
                DbTransactionManager.RecoverTable(target)
                XunitAssert.Empty(DbTransactionManager.InspectJournalArtifacts(SetDefault()))
            }, FALSE)
            RETURN

        [Theory, InlineData("alter-prepare.0"), InlineData("alter-prepare.1"), InlineData("alter-prepare.2"), ;
            InlineData("alter-prepare.3"), InlineData("alter-prepare.4"), InlineData("create-prepare.4"), ;
            InlineData("drop-prepare.1"), InlineData("select-prepare.2"), InlineData("alter-coordinator.moved")];
        PUBLIC METHOD AbandonedPreparation(spec AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(FALSE)
                CLOSE TABLES
                VAR target := Path.Combine(SetDefault(), "ddlrows.dbf")
                VAR original := File.ReadAllBytes(target)
                Crash(spec)
                XunitAssert.True(File.Exists(target + ".xs-preparing"))
                XunitAssert.NotEmpty(DbTransactionManager.InspectJournalArtifacts(SetDefault()))
                IF spec == "alter-prepare.4"
                    Crash("restore-prepare.cleanup")
                ENDIF
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", target, "ddlrows", TRUE, TRUE))
                XunitAssert.True(Seek(1, "ddlrows", "id"))
                XunitAssert.Equal("original", (STRING)FieldGet(2))
                DbCloseArea()
                DbTransactionManager.RecoverTable(target)
                XunitAssert.Equal<BYTE>(original, File.ReadAllBytes(target))
                XunitAssert.Empty(DbTransactionManager.InspectJournalArtifacts(SetDefault()))
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD PreserveUnverifiedPreparation(damaged AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(FALSE)
                CLOSE TABLES
                Crash("alter-prepare.2")
                VAR target := Path.Combine(SetDefault(), "ddlrows.dbf")
                VAR stage := XunitAssert.Single(Directory.GetFiles(SetDefault(), "_SQLDDL*.dbf"))
                VAR lease := target + ".xs-preparing"
                VAR held := Path.Combine(SetDefault(), "held")
                IF damaged
                    File.Copy(lease, held)
                    File.WriteAllText(lease, "damaged")
                ELSE
                    File.Move(stage, held)
                    File.WriteAllText(stage, "foreign")
                ENDIF
                XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.RecoverTable(target) })
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", target, "ddlrows", FALSE, TRUE))
                DbCloseArea()
                XunitAssert.True(File.Exists(lease))
                IF damaged
                    File.WriteAllBytes(lease, File.ReadAllBytes(held))
                ELSE
                    XunitAssert.Equal("foreign", File.ReadAllText(stage))
                    File.Delete(stage)
                    File.Move(held, stage)
                ENDIF
                DbTransactionManager.RecoverTable(target)
                XunitAssert.Empty(DbTransactionManager.InspectJournalArtifacts(SetDefault()))
            }, FALSE)
            RETURN

        [Theory];
        [InlineData("alter-backup.done", FALSE)];
        [InlineData("alter-install.done", TRUE)];
        [InlineData("alter-catalog.changed", TRUE)];
        [InlineData("alter-Committed.flushed", TRUE)];
        [InlineData("drop-backup.done", FALSE)];
        [InlineData("drop-catalog.changed", TRUE)];
        [InlineData("drop-Committed.flushed", TRUE)];
        [InlineData("create-install.done", FALSE)];
        [InlineData("create-marker.staged", FALSE)];
        [InlineData("create-marker.created", FALSE)];
        [InlineData("select-install.done", FALSE)];
        [InlineData("select-Committed.flushed", FALSE)];
        [InlineData("new-catalog.changed", TRUE)];
        [InlineData("new-Committed.flushed", TRUE)];
        PUBLIC METHOD DurableSchemaCrash(spec AS STRING, linked AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(linked)
                CLOSE DATABASES ALL
                CLOSE TABLES
                VAR catalog := Path.Combine(SetDefault(), "ddltest.dbc")
                VAR fresh := spec:StartsWith("new-")
                VAR target := Path.Combine(SetDefault(), IIF(fresh, "newtable.dbf", "ddlrows.dbf"))
                VAR committed := spec:EndsWith("Committed.flushed")
                Crash(spec)
                XunitAssert.True(File.Exists(target + ".xs-pending"))
                IF spec == "alter-catalog.changed"
                    Crash("restore-schema.snapshot")
                    Crash("restore-schema.restore")
                ENDIF
                IF linked
                    XunitAssert.True(Dbc.Open(catalog, FALSE, FALSE, FALSE))
                    Dbc.Select("ddltest")
                    VAR table := DbcManager.ActiveDatabase:FindTable(IIF(fresh, "newtable", "ddlrows"))
                    IF fresh
                        XunitAssert.Equal(committed, table != NULL)
                    ELSEIF spec:StartsWith("drop-") .AND. committed
                        XunitAssert.Null(table)
                    ELSE
                        XunitAssert.Equal(IIF(committed, 4, 3), table:Fields:Count)
                    ENDIF
                ENDIF
                IF fresh .OR. (spec:StartsWith("drop-") .AND. committed)
                    XunitAssert.Equal(fresh .AND. committed, File.Exists(target))
                ELSE
                    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", target, "ddlrows", TRUE, TRUE))
                    IF spec == "select-Committed.flushed"
                        XunitAssert.Equal(9, (INT)FieldGet(1))
                    ELSE
                        XunitAssert.Equal(IIF(committed, 4, 3), (INT)FCount())
                        XunitAssert.True(Seek(1, "ddlrows", "id"))
                        XunitAssert.Equal("original", (STRING)FieldGet(2))
                        XunitAssert.True(IsNull(FieldGet(3)))
                        DbGoTo(2)
                        XunitAssert.True(Deleted())
                    ENDIF
                ENDIF
                XunitAssert.Empty(Directory.GetFiles(SetDefault(), "*.xs-pending*"))
                XunitAssert.Empty(Directory.GetFiles(SetDefault(), "_SQLBAK*"))
                XunitAssert.Empty(Directory.GetFiles(SetDefault(), "_SQLDDL*"))
            }, FALSE)
            RETURN

        [Theory, InlineData("decision", FALSE), InlineData("Committed.1", TRUE)];
        PUBLIC METHOD DurableSchemaDecision(point AS STRING, published AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(FALSE)
                DbTransactionManager.TransactionDurability := TRUE
                TRY
                    TransactionFault.Probe({step =>
                        IF step == point .OR. step == "resolve"
                            THROW IOException{"Blocked " + step}
                        ENDIF
                    })
                    XunitAssert.ThrowsAny<Exception>({ => ExecuteChange("alter") })
                    XunitAssert.True(DbTransactionManager.DecisionPending)
                    XunitAssert.Equal(0, TxnLevel())
                    XunitAssert.Equal(DbTransactionOutcome.RecoveryPending, DbTransactionManager.LastOutcome)
                    XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.Rollback() })
                    XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.BeginTransaction() })
                    XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.ResolvePendingCommit() })
                    TransactionFault.Probe(NULL)
                    VAR outcome := DbTransactionManager.ResolvePendingCommit()
                    XunitAssert.Equal(IIF(published, DbTransactionOutcome.Committed, DbTransactionOutcome.RolledBack), outcome)
                    XunitAssert.False(DbTransactionManager.DecisionPending)
                    CLOSE TABLES
                    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", "ddlrows.dbf", "ddlrows", TRUE, TRUE))
                    XunitAssert.Equal(IIF(published, 4, 3), (INT)FCount())
                FINALLY
                    TransactionFault.Probe(NULL)
                    IF DbTransactionManager.DecisionPending
                        DbTransactionManager.ResolvePendingCommit()
                    ENDIF
                    DbTransactionManager.TransactionDurability := FALSE
                END TRY
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD DurableSchemaCleanup() AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(FALSE)
                DbTransactionManager.TransactionDurability := TRUE
                TRY
                    TransactionFault.Probe({step =>
                        IF step == "cleanup"
                            THROW IOException{"Blocked cleanup"}
                        ENDIF
                    })
                    ExecuteChange("alter")
                    XunitAssert.True(DbTransactionManager.CleanupPending)
                    XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.RetryCleanup() })
                    TransactionFault.Probe(NULL)
                    DbTransactionManager.RetryCleanup()
                    XunitAssert.False(DbTransactionManager.CleanupPending)
                    XunitAssert.Equal(DbTransactionOutcome.Committed, DbTransactionManager.LastOutcome)
                    XunitAssert.Equal(4, (INT)FCount())
                FINALLY
                    TransactionFault.Probe(NULL)
                    DbTransactionManager.RetryCleanup()
                    DbTransactionManager.TransactionDurability := FALSE
                END TRY
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD DurableSchemaForeignBackup() AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(FALSE)
                CLOSE TABLES
                Crash("alter-backup.done")
                VAR backup := XunitAssert.Single(Directory.GetFiles(SetDefault(), "_SQLBAK*.dbf"))
                VAR held := Path.Combine(SetDefault(), "held.dbf")
                VAR target := Path.Combine(SetDefault(), "ddlrows.dbf")
                File.Move(backup, held)
                XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.RecoverTable(target) })
                File.WriteAllText(backup, "foreign")
                XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.RecoverTable(target) })
                XunitAssert.Equal("foreign", File.ReadAllText(backup))
                XunitAssert.True(File.Exists(target + ".xs-pending"))
                File.Delete(backup)
                File.Move(held, backup)
                DbTransactionManager.RecoverTable(target)
                XunitAssert.True(File.Exists(target))
                XunitAssert.False(File.Exists(target + ".xs-pending"))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD DurableSchemaMissingCommittedReplacement() AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(FALSE)
                CLOSE TABLES
                Crash("alter-Committed.flushed")
                VAR target := Path.Combine(SetDefault(), "ddlrows.dbf")
                VAR held := Path.Combine(SetDefault(), "held.dbf")
                File.Move(target, held)
                XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.RecoverTable(target) })
                XunitAssert.Single(Directory.GetFiles(SetDefault(), "_SQLBAK*.dbf"))
                XunitAssert.True(File.Exists(target + ".xs-pending"))
                File.Move(held, target)
                DbTransactionManager.RecoverTable(target)
                XunitAssert.Empty(Directory.GetFiles(SetDefault(), "_SQLBAK*"))
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", target, "ddlrows", TRUE, TRUE))
                XunitAssert.Equal(4, (INT)FCount())
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD DurableSchemaAlternateDestination() AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(TRUE)
                CLOSE TABLES
                VAR original := Path.Combine(SetDefault(), "ddlrows.dbf")
                VAR savedBytes := Convert.ToBase64String(File.ReadAllBytes(original))
                CREATE CURSOR srcrows (id I)
                INSERT INTO srcrows VALUES (9)
                VAR safety := SetSafety()
                DbTransactionManager.TransactionDurability := TRUE
                TRY
                    SetSafety(FALSE)
                    TransactionFault.Probe({step =>
                        IF step == "decision"
                            THROW IOException{"Blocked destination commit"}
                        ENDIF
                    })
                    VAR failure := XunitAssert.ThrowsAny<Exception>({ =>
                        SELECT id FROM srcrows INTO TABLE newdest DATABASE ddltest NAME ddlrows
                    })
                    XunitAssert.Contains("Blocked destination commit", failure:ToString())
                    TransactionFault.Probe(NULL)
                    XunitAssert.Equal(savedBytes, Convert.ToBase64String(File.ReadAllBytes(original)))
                    XunitAssert.False(File.Exists(Path.Combine(SetDefault(), "newdest.dbf")))
                    XunitAssert.Equal(3, DbcManager.ActiveDatabase:FindTable("ddlrows"):Fields:Count)
                    SELECT id FROM srcrows INTO TABLE newdest DATABASE ddltest NAME ddlrows
                    XunitAssert.Equal(1, DbcManager.ActiveDatabase:FindTable("ddlrows"):Fields:Count)
                    XunitAssert.True(File.Exists(original))
                    XunitAssert.Empty(Directory.GetFiles(SetDefault(), "*.xs-pending*"))
                FINALLY
                    TransactionFault.Probe(NULL)
                    SetSafety(safety)
                    DbTransactionManager.TransactionDurability := FALSE
                END TRY
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD SelectStageCleanup(transient AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE DATABASE stage_db
                CLOSE DATABASES ALL
                CREATE DATABASE caller_db
                VAR previous := DbcManager.ActiveDatabase
                CREATE CURSOR srcrows (id I)
                INSERT INTO srcrows VALUES (9)
                VAR caller := RuntimeState.Workareas:CurrentWorkarea
                VAR failure := IOException{"SELECT install failed"}
                VAR cleanup := IOException{"Stage removal blocked"}
                LOCAL stage := NULL AS STRING
                LOCAL attempts := 0 AS INT
                TRY
                    Install({ op, fileName =>
                        IF fileName:EndsWith(".dbf", StringComparison.OrdinalIgnoreCase)
                            IF op == "install"
                                THROW failure
                            ELSEIF op == "stage.cleanup"
                                stage := fileName
                                attempts++
                                IF !transient .OR. attempts == 1
                                    THROW cleanup
                                ENDIF
                            ENDIF
                        ENDIF
                    })
                    _TALLY := 87
                    VAR caught := XunitAssert.ThrowsAny<Exception>({ =>
                        SELECT id FROM srcrows INTO TABLE newdest DATABASE stage_db
                    })
                    IF transient
                        XunitAssert.Same(failure, caught)
                    ELSE
                        VAR aggregate := XunitAssert.IsType<AggregateException>(caught)
                        XunitAssert.Same(failure, aggregate:InnerExceptions[0])
                        XunitAssert.Contains(cleanup, aggregate:Flatten():InnerExceptions)
                    ENDIF
                    XunitAssert.Equal(2, attempts)
                    // A second, unguarded delete must not bypass the failed recovery.
                    XunitAssert.Equal(!transient, File.Exists(stage))
                    XunitAssert.False(File.Exists(Path.Combine(SetDefault(), "newdest.dbf")))
                    XunitAssert.Equal(87, (INT)_TALLY)
                    XunitAssert.Same(previous, DbcManager.ActiveDatabase)
                    XunitAssert.Null(DbcManager.FindDatabaseByName("stage_db"))
                    XunitAssert.Same(caller, RuntimeState.Workareas:CurrentWorkarea)
                    XunitAssert.Equal(1, RuntimeState.Workareas:OpenAliases:Count)
                FINALLY
                    Install(NULL)
                    IF File.Exists(stage)
                        File.Delete(stage)
                    ENDIF
                END TRY
                SELECT id FROM srcrows INTO TABLE newdest DATABASE stage_db
                XunitAssert.Equal(9, (INT)FieldGet(1))
                XunitAssert.Same(previous, DbcManager.ActiveDatabase)
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD DurableSchemaInsideTransaction() AS VOID
            RunInEmbeddedSqlScope({ =>
                DbTransactionManager.TransactionDurability := TRUE
                TRY
                    BEGIN TRANSACTION
                    TransactionFault.Probe({step =>
                        THROW IOException{"Unexpected journal " + step}
                    })
                    CREATE TABLE freeinside FREE (id I)
                    XunitAssert.Equal(1, TxnLevel())
                    TransactionFault.Probe(NULL)
                    ROLLBACK
                    XunitAssert.True(File.Exists(Path.Combine(SetDefault(), "freeinside.dbf")))
                    XunitAssert.Empty(Directory.GetFiles(SetDefault(), "*.xs-pending*"))
                FINALLY
                    TransactionFault.Probe(NULL)
                    DbTransactionManager.RollbackAll()
                    DbTransactionManager.TransactionDurability := FALSE
                END TRY
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DurableSchemaRollback(linked AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(linked)
                DbTransactionManager.TransactionDurability := TRUE
                TRY
                    Install({op, name =>
                        IF op == IIF(linked, "catalog.changed", "alter.open")
                            THROW IOException{"Schema failure"}
                        ENDIF
                    })
                    VAR failure := XunitAssert.ThrowsAny<Exception>({ => ExecuteChange("alter") })
                    XunitAssert.Contains("Schema failure", failure:ToString())
                    Install(NULL)
                    XunitAssert.Equal(0, TxnLevel())
                    XunitAssert.Equal(DbTransactionOutcome.RolledBack, DbTransactionManager.LastOutcome)
                    XunitAssert.Equal(3, (INT)FCount())
                    XunitAssert.True(Deleted())
                    ExecuteChange("alter")
                    XunitAssert.Equal(4, (INT)FCount())
                    XunitAssert.Equal(DbTransactionOutcome.Committed, DbTransactionManager.LastOutcome)
                    ExecuteChange("drop")
                    XunitAssert.False(File.Exists("ddlrows.dbf"))
                FINALLY
                    Install(NULL)
                    DbTransactionManager.TransactionDurability := FALSE
                END TRY
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD AlterRejectsNullCandidate() AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(TRUE)
                VAR failure := XunitAssert.ThrowsAny<Exception>({ =>
                    ALTER TABLE ddlrows ADD UNIQUE qty TAG qtykey
                })
                XunitAssert.Contains("NULL", failure:Message:ToUpperInvariant())
                XunitAssert.Single(DbcManager.ActiveDatabase:FindTable("ddlrows"):Indexes)
                XunitAssert.Equal(1, (INT)OrdCount())
                XunitAssert.True(Seek(1, "ddlrows", "id"))
                XunitAssert.True(IsNull(FieldGet(3)))
            }, FALSE)
            RETURN

        [Theory, InlineData("catalog.index", FALSE), InlineData("catalog.index", TRUE)];
        [InlineData("catalog.changed", FALSE), InlineData("catalog.changed", TRUE)];
        PUBLIC METHOD StandaloneCandidateRollback(stepName AS STRING, existing AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE DATABASE ddltest
                CREATE TABLE ddlrows (id I, qty I)
                INSERT INTO ddlrows VALUES (1, 21)
                INSERT INTO ddlrows VALUES (2, 11)
                IF existing
                    ExecuteChange("candidate")
                    OrdSetFocus("idcopy")
                ENDIF
                VAR files := Directory.GetFiles(SetDefault()):Length
                LOCAL injected := FALSE AS LOGIC
                TRY
                    Install({op, name =>
                        IF op == stepName
                            injected := TRUE
                            THROW IOException{"Failed " + op}
                        ENDIF
                    })
                    XunitAssert.ThrowsAny<Exception>((Action){ =>
                        INDEX ON qty TAG byqty CANDIDATE
                    })
                FINALLY
                    Install(NULL)
                END TRY
                XunitAssert.True(injected)
                IF existing
                    XunitAssert.Equal("IDCOPY", ((STRING)OrdName()):ToUpperInvariant())
                ENDIF
                CheckCandidateTags(existing, FALSE)
                ReopenCandidateTable()
                CheckCandidateTags(existing, FALSE)
                XunitAssert.Equal(files, Directory.GetFiles(SetDefault()):Length)

                INDEX ON qty TAG byqty CANDIDATE
                CheckCandidateTags(existing, TRUE)
                ReopenCandidateTable()
                CheckCandidateTags(existing, TRUE)
                XunitAssert.Equal(files + IIF(existing, 0, 1), Directory.GetFiles(SetDefault()):Length)
            }, FALSE)
            RETURN

        [Theory, InlineData("catalog.retire", FALSE), InlineData("catalog.index", FALSE)];
        [InlineData("catalog.changed", FALSE), InlineData("catalog.changed", TRUE)];
        PUBLIC METHOD StandaloneCandidateReplacementFailure(stepName AS STRING, remove AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE DATABASE ddltest
                CREATE TABLE ddlrows (id I, qty I)
                INSERT INTO ddlrows VALUES (1, 21)
                INSERT INTO ddlrows VALUES (2, 11)
                INDEX ON id TAG idcopy CANDIDATE
                DbGoTo(2)
                LOCAL injected := FALSE AS LOGIC
                TRY
                    Install({op, name =>
                        IF op == stepName
                            injected := TRUE
                            THROW IOException{"Failed " + op}
                        ENDIF
                    })
                    XunitAssert.ThrowsAny<Error>((Action){ =>
                        IF remove
                            DELETE TAG idcopy
                        ELSE
                            INDEX ON qty TAG idcopy
                        ENDIF
                    })
                FINALLY
                    Install(NULL)
                END TRY
                XunitAssert.True(injected)
                XunitAssert.Equal(2, (INT)RecNo())
                XunitAssert.True(Candidate())
                CheckCandidateTags(TRUE, FALSE)
                ReopenCandidateTable()
                CheckCandidateTags(TRUE, FALSE)
                IF remove
                    DELETE TAG idcopy
                    CheckCandidateTags(FALSE, FALSE)
                ELSE
                    INDEX ON qty TAG idcopy
                    XunitAssert.False(Candidate())
                    XunitAssert.True(DbSeek(11))
                ENDIF
            }, FALSE)
            RETURN

        PRIVATE STATIC METHOD ReopenCandidateTable() AS VOID
            CLOSE DATABASES ALL
            OPEN DATABASE ddltest EXCLUSIVE
            USE ddlrows EXCLUSIVE
            RETURN

        PRIVATE STATIC METHOD CheckCandidateTags(existing AS LOGIC, added AS LOGIC) AS VOID
            VAR expected := IIF(existing, 1, 0) + IIF(added, 1, 0)
            XunitAssert.Equal(expected, DbcManager.ActiveDatabase:FindTable("ddlrows"):Indexes:Count)
            XunitAssert.Equal(expected, (INT)OrdCount())
            XunitAssert.Equal(expected > 0, File.Exists(Path.Combine(SetDefault(), "ddlrows.cdx")))
            IF existing
                XunitAssert.True((LOGIC)DbOrderInfo(DbOrder_Info.DBOI_CANDIDATE, NIL, "idcopy"))
                XunitAssert.True(Seek(1, "ddlrows", "idcopy"))
                XunitAssert.Equal(21, (INT)FieldGet(2))
            ENDIF
            IF added
                XunitAssert.True((LOGIC)DbOrderInfo(DbOrder_Info.DBOI_CANDIDATE, NIL, "byqty"))
                XunitAssert.True(Seek(11, "ddlrows", "byqty"))
                XunitAssert.Equal(2, (INT)FieldGet(1))
            ENDIF
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CombinedAlterRollback(durable AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(TRUE)
                DbTransactionManager.TransactionDurability := durable
                TRY
                    FOREACH VAR point IN <STRING>{"catalog.field", "catalog.index", "catalog.relation", "alter.open", "catalog.changed"}
                        Install({op, name =>
                            IF op == point
                                THROW IOException{"Failed " + point}
                            ENDIF
                        })
                        VAR failure := XunitAssert.ThrowsAny<Exception>({ => ExecuteChange("combined") })
                        Install(NULL)
                        XunitAssert.Contains("Failed " + point, failure:ToString())
                        VAR table := DbcManager.ActiveDatabase:FindTable("ddlrows")
                        XunitAssert.Empty(table:Relations)
                        XunitAssert.Single(table:Indexes)
                        XunitAssert.Equal(3, table:Fields:Count)
                        XunitAssert.Equal(3, (INT)FCount())
                        XunitAssert.True(Deleted())
                        XunitAssert.Equal("second", (STRING)FieldGet(2))
                    NEXT
                    ExecuteChange("combined")
                    XunitAssert.Single(DbcManager.ActiveDatabase:FindTable("ddlrows"):Relations)
                FINALLY
                    Install(NULL)
                    DbTransactionManager.TransactionDurability := FALSE
                END TRY
            }, FALSE)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD PrimaryAndFieldRollback(durable AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(TRUE)
                ALTER TABLE ddlrows DROP PRIMARY KEY
                ALTER TABLE ddlrows ALTER COLUMN id SET DEFAULT 9
                VAR original := DbcManager.ActiveDatabase:FindTable("ddlrows"):Fields[0]:Properties:GetValue<STRING>(DatabasePropertyType.DefaultValue)
                DbTransactionManager.TransactionDurability := durable
                TRY
                    LOCAL writes := 0 AS INT
                    Install({op, name =>
                        IF op == "catalog.properties"
                            writes++
                            IF writes == 2
                                THROW IOException{"Failed primary update"}
                            ENDIF
                        ENDIF
                    })
                    VAR failure := XunitAssert.ThrowsAny<Exception>({ => RedefinePrimary() })
                    XunitAssert.Contains("Failed primary update", failure:ToString())
                FINALLY
                    Install(NULL)
                    DbTransactionManager.TransactionDurability := FALSE
                END TRY
                VAR table := DbcManager.ActiveDatabase:FindTable("ddlrows")
                XunitAssert.Empty(table:Indexes)
                XunitAssert.Equal(original, table:Fields[0]:Properties:GetValue<STRING>(DatabasePropertyType.DefaultValue))
                RedefinePrimary()
                XunitAssert.Single(DbcManager.ActiveDatabase:FindTable("ddlrows"):Indexes)
            }, FALSE)
            RETURN

        PRIVATE STATIC METHOD RedefinePrimary() AS VOID
            ALTER TABLE ddlrows ALTER COLUMN id I DEFAULT 12 PRIMARY KEY
            RETURN

        [Theory, InlineData("rename"), InlineData("default"), InlineData("candidate")];
        PUBLIC METHOD AlterMetadataRollback(command AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(TRUE)
                TRY
                    Install({op, name =>
                        IF op == "catalog.changed"
                            THROW IOException{"Catalog failure"}
                        ENDIF
                    })
                    VAR failure := XunitAssert.ThrowsAny<Exception>({ => ExecuteChange(command) })
                    XunitAssert.Contains("Catalog failure", failure:ToString())
                FINALLY
                    Install(NULL)
                END TRY
                VAR table := DbcManager.ActiveDatabase:FindTable("ddlrows")
                XunitAssert.Equal("QTY", table:Fields[2]:ObjectName:ToUpperInvariant())
                XunitAssert.Single(table:Indexes)
                XunitAssert.Equal(1, (INT)OrdCount())
                XunitAssert.Equal(3, (INT)FieldPos("qty"))
                XunitAssert.True(Deleted())
                XunitAssert.Equal(22, (INT)FieldGet(3))
                XunitAssert.True(Seek(1, "ddlrows", "id"))
                XunitAssert.Equal("original", (STRING)FieldGet(2))
                ExecuteChange(command)
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD DurableSchemaRejectsSharedCatalog() AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(TRUE)
                CLOSE DATABASES ALL
                XunitAssert.True(Dbc.Open(Path.Combine(SetDefault(), "ddltest.dbc"), TRUE, FALSE, FALSE))
                Dbc.Select("ddltest")
                DbTransactionManager.TransactionDurability := TRUE
                TRY
                    VAR failure := XunitAssert.ThrowsAny<Exception>({ => ExecuteChange("drop") })
                    XunitAssert.Contains("exclusive writable catalog", failure:ToString())
                    XunitAssert.True(File.Exists("ddlrows.dbf"))
                    XunitAssert.Empty(Directory.GetFiles(SetDefault(), "*.xs-pending*"))
                FINALLY
                    DbTransactionManager.TransactionDurability := FALSE
                END TRY
            }, FALSE)
            RETURN

        [Theory];
        [InlineData("create", "create.stage", "", "")];
        [InlineData("create", "create.open", "", "area.restore")];
        [InlineData("create", "create.tag", "", "restore")];
        [InlineData("alter", "alter.partial", "", "")];
        [InlineData("alter", "alter.flush", "", "")];
        [InlineData("alter", "alter.copy", "", "stage.cleanup")];
        [InlineData("alter", "alter.index", "", "")];
        [InlineData("alter", "backup", ".dbf", "")];
        [InlineData("alter", "backup", ".fpt", "")];
        [InlineData("alter", "backup", ".cdx", "restore")];
        [InlineData("alter", "install", ".dbf", "")];
        [InlineData("alter", "install", ".fpt", "undo.install")];
        [InlineData("alter", "install", ".cdx", "restore")];
        [InlineData("alter", "alter.open", "", "area.restore")];
        [InlineData("drop", "backup", ".cdx", "restore")];
        [InlineData("drop", "catalog.changed", "", "catalog.restore")];
        [InlineData("drop", "catalog.changed", "", "catalog.flush")];
        [InlineData("alter", "catalog.changed", "", "catalog.restore")];
        [InlineData("select", "install", ".dbf", "restore")];
        PUBLIC METHOD RestoreOriginal(command AS STRING, stepName AS STRING, suffix AS STRING, secondary AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR linked := stepName:StartsWith("catalog.")
                IF command == "select"
                    CREATE CURSOR srcrows (id I)
                    INSERT INTO srcrows VALUES (9)
                ENDIF
                PrepareRows(linked)
                LOCAL fired := FALSE AS LOGIC
                LOCAL retried := FALSE AS LOGIC
                TRY
                    Install({ op, fileName =>
                        IF !fired .AND. op == stepName .AND. fileName:EndsWith(suffix, StringComparison.OrdinalIgnoreCase)
                            fired := TRUE
                            THROW IOException{"Injected " + op}
                        ENDIF
                        IF fired .AND. !retried .AND. op == secondary
                            retried := TRUE
                            THROW IOException{"Secondary " + op}
                        ENDIF
                    })
                    VAR failure := XunitAssert.ThrowsAny<Exception>({ => ExecuteChange(command) })
                    XunitAssert.Contains("Injected " + stepName, failure:ToString())
                    XunitAssert.False(failure IS AggregateException, failure:ToString())
                FINALLY
                    Install(NULL)
                END TRY
                XunitAssert.True(fired)
                XunitAssert.Equal(secondary:Length > 0, retried)
                XunitAssert.Equal("DDLROWS", Alias():ToUpperInvariant())
                XunitAssert.Equal(2, (INT)RecNo())
                XunitAssert.Equal("ID", ((STRING)OrdName()):ToUpperInvariant())
                XunitAssert.True(Deleted())
                DbCloseArea()
                IF linked
                    CLOSE DATABASES ALL
                    XunitAssert.True(Dbc.Open(Path.Combine(SetDefault(), "ddltest.dbc"), FALSE, FALSE, FALSE))
                    Dbc.Select("ddltest")
                    XunitAssert.Equal(3, DbcManager.ActiveDatabase:FindTable("ddlrows"):Fields:Count)
                ENDIF
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), "ddlrows.dbf"), "ddlrows", FALSE, FALSE))
                XunitAssert.Equal(3, (INT)FCount())
                XunitAssert.Equal(2, (INT)RecCount())
                XunitAssert.True(Seek(1, "ddlrows", "id"))
                XunitAssert.Equal("original", (STRING)FieldGet(2))
                XunitAssert.True(IsNull(FieldGet(3)))
                XunitAssert.Empty(Directory.GetFiles(SetDefault(), "_SQL*"))
                ExecuteChange(command)
            }, FALSE)
            RETURN

        [Theory, InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX")];
        PUBLIC METHOD RejectLegacyRegistration(driver AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(TRUE)
                VAR fileName := Path.Combine(SetDefault(), "regular.dbf")
                XunitAssert.True(DbCreate(fileName, {{"id", "N", 8, 0}}, driver, TRUE, "regular"))
                INSERT INTO regular VALUES (42)
                USE IN regular
                VAR original := Convert.ToBase64String(File.ReadAllBytes(fileName))
                XunitAssert.False(DbcManager.AddTable(fileName, "regular"))
                XunitAssert.Null(DbcManager.ActiveDatabase:FindTable("regular"))
                XunitAssert.Equal(original, Convert.ToBase64String(File.ReadAllBytes(fileName)))
                RuntimeState.LastRddError := NULL
                XunitAssert.True(DbUseArea(TRUE, driver, fileName, "regular", FALSE, FALSE))
                XunitAssert.Equal(42, (INT)FieldGet(1))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD RefuseWrongOwner() AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(TRUE)
                VAR owner := DbcManager.ActiveDatabase
                VAR fileName := (STRING)DbInfo(DBI_FULLPATH)
                VAR otherPath := Path.Combine(SetDefault(), "other.dbc")
                XunitAssert.True(Dbc.Create(otherPath))
                Dbc.Select("ddltest")
                VAR link := (IDbCatalogLink)RuntimeState.Workareas:CurrentWorkarea
                link:WriteRelativeBacklink(otherPath)
                USE IN ddlrows
                VAR original := File.ReadAllBytes(fileName)
                XunitAssert.False(DbcManager.RemoveTable("ddlrows", FALSE, FALSE))
                RuntimeState.LastRddError := NULL
                XunitAssert.False(DbcManager.RemoveTable("ddlrows", TRUE, FALSE))
                XunitAssert.Same(owner, DbcManager.ActiveDatabase)
                XunitAssert.NotNull(owner:FindTable("ddlrows"))
                XunitAssert.Equal(original, File.ReadAllBytes(fileName))
                RuntimeState.LastRddError := NULL
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD FailedLinkRecoveryReportsBothErrors() AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(TRUE)
                USE IN ddlrows
                TRY
                    Install({ op, target =>
                        IF op == "catalog.link.changed" .OR. op == "catalog.link.restore"
                            THROW IOException{"Failed " + op}
                        ENDIF
                    })
                    XunitAssert.False(DbcManager.RemoveTable("ddlrows", FALSE, FALSE))
                    VAR failure := XunitAssert.IsType<AggregateException>(RuntimeState.LastRddError)
                    XunitAssert.Contains("Failed catalog.link.changed", failure:ToString())
                    XunitAssert.Contains("Failed catalog.link.restore", failure:ToString())
                    XunitAssert.NotNull(DbcManager.ActiveDatabase:FindTable("ddlrows"))
                FINALLY
                    Install(NULL)
                    RuntimeState.LastRddError := NULL
                END TRY
            }, FALSE)
            RETURN

        [Theory, InlineData("catalog.link.flush", TRUE), InlineData("catalog.link.flush", FALSE)];
        [InlineData("catalog.link.changed", TRUE), InlineData("catalog.link.changed", FALSE)];
        [InlineData("catalog.retire", TRUE), InlineData("catalog.link", FALSE)];
        PUBLIC METHOD StandaloneLinkRecovery(stepName AS STRING, detach AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(TRUE)
                VAR database := DbcManager.ActiveDatabase
                VAR fileName := (STRING)DbInfo(DBI_FULLPATH)
                USE IN ddlrows
                IF !detach
                    XunitAssert.True(DbcManager.RemoveTable("ddlrows", FALSE, FALSE))
                ENDIF
                VAR original := File.ReadAllBytes(fileName)
                TRY
                    Install({ op, target =>
                        IF op == stepName
                            THROW IOException{"Injected backlink failure"}
                        ENDIF
                    })
                    IF detach
                        XunitAssert.False(DbcManager.RemoveTable("ddlrows", FALSE, FALSE))
                    ELSE
                        XunitAssert.False(DbcManager.AddTable(fileName, "ddlrows"))
                    ENDIF
                    XunitAssert.Contains("Injected backlink failure", RuntimeState.LastRddError:ToString())
                FINALLY
                    Install(NULL)
                    RuntimeState.LastRddError := NULL
                END TRY
                XunitAssert.Equal(original, File.ReadAllBytes(fileName))
                XunitAssert.Equal(detach, database:FindTable("ddlrows") != NULL)
                Dbc.Close("ddltest")
                XunitAssert.True(Dbc.Open(Path.Combine(SetDefault(), "ddltest.dbc"), FALSE, FALSE, FALSE))
                Dbc.Select("ddltest")
                XunitAssert.Equal(detach, DbcManager.ActiveDatabase:FindTable("ddlrows") != NULL)
                IF !detach
                    XunitAssert.True(DbcManager.AddTable(fileName, "ddlrows"))
                ENDIF
                XunitAssert.True(DbcManager.RemoveTable("ddlrows", FALSE, FALSE))
            }, FALSE)
            RETURN

        [Theory, InlineData("catalog.link"), InlineData("catalog.link.flush"), InlineData("catalog.link.changed"), InlineData("catalog.changed"), InlineData("create.tag")];
        PUBLIC METHOD FailedRegistration(stepName AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(TRUE)
                TRY
                    Install({ op, fileName =>
                        IF op == stepName
                            THROW IOException{"Failed registration"}
                        ENDIF
                    })
                    VAR failure := XunitAssert.ThrowsAny<Exception>({ =>
                        CREATE TABLE newchild (id I PRIMARY KEY, parentid I REFERENCES ddlrows, description M)
                    })
                    XunitAssert.Contains("Failed registration", failure:ToString())
                FINALLY
                    Install(NULL)
                END TRY
                XunitAssert.False(Used("newchild"))
                XunitAssert.Null(DbcManager.ActiveDatabase:FindTable("newchild"))
                XunitAssert.Empty(Directory.GetFiles(SetDefault(), "newchild.*"))
                XunitAssert.Empty(Directory.GetFiles(SetDefault(), "_SQL*"))
                CREATE TABLE newchild (id I PRIMARY KEY, parentid I REFERENCES ddlrows, description M)
                DROP TABLE newchild
                DROP TABLE ddlrows
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD BackupCleanup(transient AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(FALSE)
                LOCAL attempts := 0 AS INT
                TRY
                    Install({ op, fileName =>
                        IF op == "cleanup" .AND. fileName:EndsWith(".dbf", StringComparison.OrdinalIgnoreCase)
                            attempts += 1
                            IF !transient .OR. attempts == 1
                                THROW IOException{"Blocked backup"}
                            ENDIF
                        ENDIF
                    })
                    ALTER TABLE ddlrows ADD COLUMN extra I
                FINALLY
                    Install(NULL)
                END TRY
                XunitAssert.Equal(2, attempts)
                XunitAssert.Equal(4, (INT)FCount())
                XunitAssert.Equal(IIF(transient, 0, 1), Directory.GetFiles(SetDefault(), "_SQLBAK*"):Length)
                XunitAssert.True(Seek(1, "ddlrows", "id"))
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD RemovalConflictingFile(late AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiCatalog()
                CREATE TABLE ddlrows (id I)
                INSERT INTO ddlrows VALUES (7)
                VAR fileName := (STRING)DbInfo(DBI_FULLPATH)
                VAR stray := Path.ChangeExtension(fileName, ".fpt")
                TRY
                    IF late
                        USE IN ddlrows
                        Install({ op, target =>
                            IF op == "backup.done" .AND. target:EndsWith(".dbf", StringComparison.OrdinalIgnoreCase)
                                File.WriteAllText(stray, "unrelated")
                            ENDIF
                        })
                    ELSE
                        File.WriteAllText(stray, "unrelated")
                    ENDIF
                    XunitAssert.False(DbcManager.RemoveTable("ddlrows", TRUE, FALSE))
                FINALLY
                    Install(NULL)
                    RuntimeState.LastRddError := NULL
                END TRY
                XunitAssert.Equal(!late, Used("ddlrows"))
                XunitAssert.Equal("unrelated", File.ReadAllText(stray))
                XunitAssert.True(File.Exists(fileName))
                XunitAssert.NotNull(DbcManager.ActiveDatabase:FindTable("ddlrows"))
                XunitAssert.Empty(Directory.GetFiles(SetDefault(), "_SQLBAK*"))
            }, FALSE)
            RETURN

        [Theory, InlineData("drop"), InlineData("remove"), InlineData("create"), InlineData("alter"), InlineData("select")];
        PUBLIC METHOD UnclaimedCompanions(command AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                IF command == "remove"
                    CreateRiCatalog()
                    CREATE TABLE ddlrows (id I)
                ELSE
                    CREATE TABLE ddlrows FREE (id I)
                ENDIF
                INSERT INTO ddlrows VALUES (7)
                VAR fileName := (STRING)DbInfo(DBI_FULLPATH)
                USE IN ddlrows
                VAR original := Convert.ToBase64String(File.ReadAllBytes(fileName))
                CREATE CURSOR srcrows (id I)
                INSERT INTO srcrows VALUES (9)
                FOREACH VAR ext IN <STRING>{".fpt", ".cdx"}
                    VAR stray := Path.ChangeExtension(fileName, ext)
                    File.WriteAllText(stray, "unrelated")
                    TRY
                        FOREACH VAR durable IN <LOGIC>{FALSE, TRUE}
                            DbTransactionManager.TransactionDurability := durable
                            IF command == "remove"
                                XunitAssert.False(DbcManager.RemoveTable("ddlrows", !durable, durable))
                                XunitAssert.Contains("Unclaimed", RuntimeState.LastRddError:Message)
                                RuntimeState.LastRddError := NULL
                                XunitAssert.NotNull(DbcManager.ActiveDatabase:FindTable("ddlrows"))
                            ELSE
                                VAR failure := XunitAssert.ThrowsAny<Exception>({ => ExecuteChange(command) })
                                XunitAssert.Contains("Unclaimed", failure:ToString())
                            ENDIF
                            XunitAssert.Equal("unrelated", File.ReadAllText(stray))
                            XunitAssert.Equal(original, Convert.ToBase64String(File.ReadAllBytes(fileName)))
                            XunitAssert.Empty(Directory.GetFiles(SetDefault(), "_SQLBAK*"))
                        NEXT
                    FINALLY
                        DbTransactionManager.TransactionDurability := FALSE
                        File.Delete(stray)
                    END TRY
                NEXT
            }, FALSE)
            RETURN

        [Theory, InlineData(".dbf"), InlineData(".fpt"), InlineData(".cdx")];
        PUBLIC METHOD LockedRemovalFile(extension AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(TRUE)
                VAR fileName := (STRING)DbInfo(DBI_FULLPATH)
                USE IN ddlrows
                BEGIN USING VAR held := FileStream{Path.ChangeExtension(fileName, extension), FileMode.Open, FileAccess.Read, FileShare.None}
                    XunitAssert.False(DbcManager.RemoveTable("ddlrows", TRUE, FALSE))
                    XunitAssert.NotNull(DbcManager.ActiveDatabase:FindTable("ddlrows"))
                END USING
                RuntimeState.LastRddError := NULL
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", fileName, "checkrows", FALSE, FALSE))
                XunitAssert.True(Seek(1, "checkrows", "id"))
                XunitAssert.Equal("original", (STRING)FieldGet(2))
                XunitAssert.True(DbcManager.RemoveTable("ddlrows", TRUE, FALSE))
            }, FALSE)
            RETURN

        [Theory, InlineData("backup.done", ".dbf"), InlineData("backup.done", ".fpt"), InlineData("backup.done", ".cdx")];
        [InlineData("catalog.retire", ""), InlineData("catalog.changed", "")];
        PUBLIC METHOD RecoverRemoval(stepName AS STRING, suffix AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(TRUE)
                VAR fileName := (STRING)DbInfo(DBI_FULLPATH)
                USE IN ddlrows
                VAR memo := Path.ChangeExtension(fileName, ".fpt")
                VAR indexFile := Path.ChangeExtension(fileName, ".cdx")
                VAR beforeDbf := File.ReadAllBytes(fileName)
                VAR beforeMemo := File.ReadAllBytes(memo)
                VAR beforeIndex := File.ReadAllBytes(indexFile)
                FOREACH VAR durable IN <LOGIC>{FALSE, TRUE}
                    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", fileName, "firstalias", TRUE, FALSE))
                    DbGoTo(2)
                    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", fileName, "secondalias", TRUE, TRUE))
                    DbGoTo(1)
                    TRY
                        DbTransactionManager.TransactionDurability := durable
                        Install({ op, target =>
                            IF op == stepName .AND. target:EndsWith(suffix, StringComparison.OrdinalIgnoreCase)
                                THROW IOException{"Failed removal"}
                            ENDIF
                        })
                        XunitAssert.False(DbcManager.RemoveTable("ddlrows", !durable, durable))
                        XunitAssert.Contains("Failed removal", RuntimeState.LastRddError:ToString())
                    FINALLY
                        Install(NULL)
                        DbTransactionManager.TransactionDurability := FALSE
                        RuntimeState.LastRddError := NULL
                    END TRY
                    XunitAssert.NotNull(DbcManager.ActiveDatabase:FindTable("ddlrows"))
                    XunitAssert.Equal("SECONDALIAS", Alias():ToUpperInvariant())
                    XunitAssert.True((LOGIC)DbInfo(DBI_READONLY))
                    XunitAssert.Equal(1, (INT)RecNo())
                    XunitAssert.Equal("original", (STRING)FieldGet(2))
                    DbSelectArea("firstalias")
                    XunitAssert.Equal(2, (INT)RecNo())
                    XunitAssert.True(Deleted())
                    XunitAssert.True(Seek(1, "firstalias", "id"))
                    USE IN firstalias
                    USE IN secondalias
                    XunitAssert.Equal(beforeDbf, File.ReadAllBytes(fileName))
                    XunitAssert.Equal(beforeMemo, File.ReadAllBytes(memo))
                    XunitAssert.Equal(beforeIndex, File.ReadAllBytes(indexFile))
                    XunitAssert.Empty(Directory.GetFiles(SetDefault(), "_SQLBAK*"))
                NEXT
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD RestoreDropAliases() AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(FALSE)
                DbCloseArea()
                VAR pathName := Path.Combine(SetDefault(), "ddlrows.dbf")
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", pathName, "firstalias", TRUE, FALSE))
                DbGoTo(2)
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", pathName, "secondalias", TRUE, TRUE))
                DbGoTo(1)
                TRY
                    Install({ op, fileName =>
                        IF op == "backup" .AND. fileName:EndsWith(".cdx", StringComparison.OrdinalIgnoreCase)
                            THROW IOException{"Blocked DROP"}
                        ENDIF
                    })
                    XunitAssert.ThrowsAny<IOException>({ => ExecuteChange("drop") })
                FINALLY
                    Install(NULL)
                END TRY
                XunitAssert.Equal("SECONDALIAS", Alias():ToUpperInvariant())
                XunitAssert.Equal(1, (INT)RecNo())
                XunitAssert.True((LOGIC)DbInfo(DBI_READONLY))
                DbSelectArea("firstalias")
                XunitAssert.Equal(2, (INT)RecNo())
                XunitAssert.False((LOGIC)DbInfo(DBI_READONLY))
                DROP TABLE ddlrows
                XunitAssert.False(Used("firstalias"))
                XunitAssert.False(Used("secondalias"))
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD AutoIncrementAfterFailedAlter(opened AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE autodd FREE (id I AUTOINC NEXTVALUE 10 STEP 3, note M)
                INSERT INTO autodd (note) VALUES ("original")
                IF !opened
                    DbCloseArea()
                ENDIF
                TRY
                    Install({ op, fileName =>
                        IF op == "alter.open"
                            THROW IOException{"Failed reopen"}
                        ENDIF
                    })
                    XunitAssert.ThrowsAny<IOException>({ =>
                        ALTER TABLE autodd ADD COLUMN extra I
                    })
                FINALLY
                    Install(NULL)
                END TRY
                XunitAssert.Equal(opened, Used("autodd"))
                IF !opened
                    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), "autodd.dbf"), "autodd", FALSE, FALSE))
                ENDIF
                XunitAssert.Equal(2, (INT)FCount())
                INSERT INTO autodd (note) VALUES ("next")
                DbGoTo(2)
                XunitAssert.Equal(13, (INT)FieldGet(1))
                ALTER TABLE autodd ADD COLUMN extra I
                DbGoTo(1)
                XunitAssert.Equal(10, (INT)FieldGet(1))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD RestoreFieldProperties() AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(TRUE)
                CREATE TABLE ddrules (id I, qty I DEFAULT 5 CHECK qty >= 0)
                LOCAL attempts := 0 AS INT
                TRY
                    Install({ op, fileName =>
                        IF op == "catalog.changed"
                            THROW IOException{"After property update"}
                        ENDIF
                        IF op == "catalog.property.restore"
                            attempts += 1
                            IF attempts == 1
                                THROW IOException{"Transient restoration error"}
                            ENDIF
                        ENDIF
                    })
                    XunitAssert.ThrowsAny<IOException>({ =>
                        ALTER TABLE ddrules ALTER COLUMN qty I DEFAULT 7
                    })
                FINALLY
                    Install(NULL)
                END TRY
                XunitAssert.Equal(2, attempts)
                CLOSE DATABASES ALL
                XunitAssert.True(Dbc.Open(Path.Combine(SetDefault(), "ddltest.dbc"), FALSE, FALSE, FALSE))
                Dbc.Select("ddltest")
                INSERT INTO ddrules (id) VALUES (1)
                DbSelectArea("ddrules")
                DbGoTo(1)
                XunitAssert.Equal(5, (INT)FieldGet(2))
                XunitAssert.ThrowsAny<Error>({ =>
                    INSERT INTO ddrules VALUES (2, -1)
                })
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD PersistentRestoreFailureRetainsBackups() AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(FALSE)
                LOCAL attempts := 0 AS INT
                TRY
                    Install({ op, fileName =>
                        IF op == "alter.open"
                            THROW IOException{"Initial failure"}
                        ENDIF
                        IF op == "restore" .AND. fileName:EndsWith(".fpt", StringComparison.OrdinalIgnoreCase)
                            attempts += 1
                            THROW IOException{"Blocked " + fileName}
                        ENDIF
                    })
                    VAR failure := XunitAssert.ThrowsAny<AggregateException>({ => ExecuteChange("alter") })
                    XunitAssert.Contains("Initial failure", failure:ToString())
                    XunitAssert.Contains("Blocked", failure:ToString())
                    XunitAssert.Contains("_SQLBAK", failure:ToString())
                FINALLY
                    Install(NULL)
                END TRY
                XunitAssert.Equal(2, attempts)
                XunitAssert.Equal(2, Directory.GetFiles(SetDefault(), "_SQLBAK*"):Length)
                XunitAssert.True(File.Exists(Path.Combine(SetDefault(), "ddlrows.cdx")))
                XunitAssert.False(Used("ddlrows"))
            }, FALSE)
            RETURN
    END CLASS
END NAMESPACE
