USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.RDD
USING XSharp.RDD.Enums
USING System.Diagnostics
USING System.Threading
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE FoxEmbeddedSql.Tests


    PUBLIC CLASS SharedStressTests
        [Fact];
        PUBLIC METHOD CommitWaitsForRelatedTableOpen() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR folder := TransactionTests.CreateRiPair()
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(folder, "ri_parent.dbf"), "ri_parent", TRUE, FALSE))
                BEGIN TRANSACTION
                    DELETE FROM ri_parent WHERE id = "one"
                VAR child := Path.Combine(folder, "ri_child.dbf")
                USING VAR publisher := FileStream{child, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
                publisher:Lock(281474976710656L, 1)
                LOCAL waited := FALSE AS LOGIC
                TransactionFault.Install({op, fileName =>
                    IF op == "publication.wait" .AND. String.Equals(child, fileName, StringComparison.OrdinalIgnoreCase)
                        publisher:Unlock(281474976710656L, 1)
                        waited := TRUE
                    ENDIF
                })
                TRY
                    END TRANSACTION
                    XunitAssert.True(waited)
                    DbGoTo(1)
                    XunitAssert.True(Deleted())
                FINALLY
                    TransactionFault.Install(NULL)
                END TRY
            }, FALSE)
            RETURN

        [Theory, InlineData("record"), InlineData("dbf.flush"), InlineData("cdx.root")];
        PUBLIC METHOD CascadeFailureWithObserver(operation AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiChain()
                VAR observer := DataSession{"cascade observer"}
                VAR writer := RuntimeState.SetDataSession(observer)
                TRY
                    FOREACH VAR name IN <STRING>{"rp", "rc", "leaf"}
                        XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), name + ".dbf"), name, TRUE, TRUE))
                    NEXT
                    RuntimeState.SetDataSession(writer)
                    BEGIN TRANSACTION
                        UPDATE rp SET id = 2 WHERE id = 1
                    CheckChain(observer, 1)
                    LOCAL observed := FALSE AS LOGIC
                    TransactionFault.Install({op, fileName =>
                        IF op == operation
                            VAR previous := RuntimeState.SetDataSession(observer)
                            TRY
                                FOREACH VAR name IN <STRING>{"rp", "rc", "leaf"}
                                    DbSelectArea(name)
                                    XunitAssert.Null(observer:CurrentWorkarea:GetValue(1))
                                    XunitAssert.Equal((DWORD)Gencode.EG_LOCK_ERROR, ((Error)RuntimeState.LastRddError):GenCode)
                                NEXT
                                observed := TRUE
                            FINALLY
                                RuntimeState.SetDataSession(previous)
                            END TRY
                            THROW IOException{"Interrupted cascade on " + fileName}
                        ENDIF
                    })
                    XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.EndTransaction() })
                    TransactionFault.Install(NULL)
                    XunitAssert.True(observed)
                    XunitAssert.Equal(DbTransactionOutcome.RolledBack, DbTransactionManager.LastOutcome)
                    CheckChain(observer, 1)
                    BEGIN TRANSACTION
                        UPDATE rp SET id = 2 WHERE id = 1
                    END TRANSACTION
                    CheckChain(observer, 2)
                    BEGIN TRANSACTION
                        DELETE FROM rp WHERE id = 2
                        CheckChain(observer, 2)
                    ROLLBACK
                    CheckChain(observer, 2)
                FINALLY
                    TransactionFault.Install(NULL)
                    RuntimeState.SetDataSession(observer)
                    observer:CloseAll()
                    RuntimeState.SetDataSession(writer)
                END TRY
            }, FALSE)
            RETURN

        PRIVATE STATIC METHOD CheckChain(observer AS DataSession, expected AS INT) AS VOID
            VAR previous := RuntimeState.SetDataSession(observer)
            TRY
                SELECT p.id, l.notes FROM rp p JOIN rc c ON p.id = c.id JOIN leaf l ON c.id = l.pid INTO CURSOR chain_result
                XunitAssert.Equal(1, (INT)RecCount())
                XunitAssert.Equal(expected, (INT)FieldGet(1))
                XunitAssert.Equal("keep", (STRING)FieldGet(2))
                DbCloseArea()
            FINALLY
                RuntimeState.SetDataSession(previous)
            END TRY
            RETURN

        [Fact];
        PUBLIC METHOD ConcurrentSqlSnapshots() AS VOID
            VAR extended := Environment.GetEnvironmentVariable("XSHARP_TXN_STRESS") == "1"
            FOR VAR seed := 1 TO IIF(extended, 10, 2)
                VAR currentSeed := seed
                RunInEmbeddedSqlScope({ => RunSeed(currentSeed, extended) }, seed % 2 == 0)
            NEXT
            RETURN

        PRIVATE STATIC METHOD RunSeed(seed AS INT, extended AS LOGIC) AS VOID
            LOCAL rows := IIF(extended, 2000, 100) AS INT
            LOCAL rounds := IIF(extended, 500, 25) AS INT
            LOCAL slots := IIF(extended, 2, 1) AS INT
            CREATE TABLE mix_a FREE (id I, rev I, note M)
            CREATE TABLE mix_b FREE (id I, rev I, note M)
            FOREACH VAR name IN <STRING>{"mix_a", "mix_b"}
                DbSelectArea(name)
                FOR VAR row := 1 TO rows
                    DbAppend()
                    FieldPut(1, row)
                    FieldPut(2, 0)
                    FieldPut(3, row:ToString() + "/0")
                NEXT
                INDEX ON id TAG byid CANDIDATE
                INDEX ON rev TAG byrev
                INDEX ON id + rev TAG active FOR rev > 0
            NEXT
            CLOSE TABLES
            VAR signal := "XSharp" + Guid.NewGuid():ToString("N")
            USING VAR start := EventWaitHandle{FALSE, EventResetMode.ManualReset, signal + "go"}
            USING VAR done := EventWaitHandle{FALSE, EventResetMode.ManualReset, signal + "done"}
            VAR workers := List<TransactionWorker>{}
            VAR timer := Stopwatch.StartNew()
            TRY
                FOREACH VAR role IN <STRING>{"write", "read"}
                    FOR VAR slot := 1 TO slots
                        workers:Add(TransactionWorker{i"mix-{role}-{slot}-{seed}-{rounds}", signal, (role == "read") == (slot == 1)})
                    NEXT
                NEXT
                FOREACH VAR worker IN workers
                    worker:WaitReady()
                NEXT
                start:Set()
                DO WHILE TRUE
                    LOCAL running := FALSE AS LOGIC
                    FOR VAR index := 0 TO workers:Count - 1
                        IF index == slots .AND. !running
                            done:Set()
                        ENDIF
                        IF workers[index]:Running()
                            running := TRUE
                        ENDIF
                    NEXT
                    IF !running
                        EXIT
                    ENDIF
                    XunitAssert.True(timer:Elapsed.TotalSeconds < IIF(extended, 900, 120), i"Deadline for seed {seed}")
                    Thread.Sleep(10)
                ENDDO
            FINALLY
                done:Set()
                FOREACH VAR worker IN workers
                    worker:Dispose()
                NEXT
            END TRY
            FOREACH VAR name IN <STRING>{"mix_a", "mix_b"}
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), name + ".dbf"), name, FALSE, FALSE))
                XunitAssert.Equal(rows, (INT)RecCount())
                FOR VAR row := 1 TO rows
                    DbGoTo(row)
                    VAR expected := IIF(row <= slots, rounds - 1, 0)
                    XunitAssert.Equal(row, (INT)FieldGet(1))
                    XunitAssert.Equal(expected, (INT)FieldGet(2))
                    XunitAssert.Equal(row:ToString() + "/" + expected:ToString(), (STRING)FieldGet(3))
                    XunitAssert.False(Deleted())
                    XunitAssert.True(Seek(row, name, "byid"))
                    XunitAssert.Equal(row, (INT)RecNo())
                NEXT
                FOR VAR slot := 1 TO slots
                    XunitAssert.True(Seek(slot + rounds - 1, name, "active"))
                    XunitAssert.Equal(slot, (INT)RecNo())
                NEXT
                OrdSetFocus("byrev")
                DbGoTop()
                VAR seen := HashSet<INT>{}
                FOR VAR position := 1 TO rows
                    XunitAssert.False(Eof())
                    VAR number := (INT)RecNo()
                    XunitAssert.InRange(number, 1, rows)
                    XunitAssert.True(seen:Add(number))
                    XunitAssert.Equal(IIF(position <= rows - slots, 0, rounds - 1), (INT)FieldGet(2))
                    DbSkip()
                NEXT
                XunitAssert.True(Eof())
                OrdSetFocus("active")
                DbGoTop()
                FOR VAR number := 1 TO slots
                    XunitAssert.Equal(number, (INT)RecNo())
                    DbSkip()
                NEXT
                XunitAssert.True(Eof())
                XunitAssert.False(Seek(rounds, name, "byrev"))
                XunitAssert.True(Seek(rounds - 1, name, "byrev"))
                DbCloseArea()
            NEXT
            RETURN

        [Theory, InlineData(TRUE, "hold-row"), InlineData(FALSE, "hold-row"), InlineData(FALSE, "stage")];
        PUBLIC METHOD ContestedSchemaChanges(linked AS LOGIC, role AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR database := Path.Combine(SetDefault(), "busy.dbc")
                IF linked
                    XunitAssert.True(Dbc.Create(database))
                    XunitAssert.True(Dbc.Open(database, FALSE, FALSE, FALSE))
                    Dbc.Select("busy")
                    CREATE TABLE shared_rows (id I PRIMARY KEY, note M)
                ELSE
                    CREATE TABLE shared_rows FREE (id I, note M)
                    INDEX ON id TAG id CANDIDATE
                ENDIF
                INSERT INTO shared_rows VALUES (1, "original")
                CLOSE DATABASES ALL
                VAR signal := "XSharp" + Guid.NewGuid():ToString("N")
                USING VAR resume := EventWaitHandle{FALSE, EventResetMode.ManualReset, signal + "go"}
                USING VAR owner := TransactionWorker{role, signal}
                owner:WaitReady()
                IF linked
                    XunitAssert.True(Dbc.Open(database, TRUE, FALSE, FALSE))
                    Dbc.Select("busy")
                ENDIF
                IF !linked
                    VAR denied := XunitAssert.ThrowsAny<IOException>({ =>
                        CREATE TABLE shared_rows FREE (replacement I)
                    })
                    XunitAssert.Equal(32, _AND(denied:HResult, 65535))
                ENDIF
                FOREACH VAR operation IN <STRING>{"alter", "drop"}
                    LOCAL rejected := FALSE AS LOGIC
                    TRY
                        IF operation == "alter"
                            ALTER TABLE shared_rows ADD COLUMN extra I
                        ELSE
                            DROP TABLE shared_rows
                        ENDIF
                    CATCH failure AS Error
                        XunitAssert.Equal(1705u, failure:SubCode)
                        rejected := TRUE
                    END TRY
                    XunitAssert.True(rejected, operation)
                NEXT
                resume:Set()
                XunitAssert.Equal(0, owner:Finish())
                FOREACH VAR ext IN <STRING>{"fpt", "cdx"}
                    USING VAR held := FileStream{Path.Combine(SetDefault(), "shared_rows." + ext), FileMode.Open, FileAccess.Read, FileShare.ReadWrite}
                    VAR failure := XunitAssert.ThrowsAny<Error>({ =>
                        DROP TABLE shared_rows
                    })
                    XunitAssert.Equal(1705u, failure:SubCode)
                    XunitAssert.True(File.Exists(Path.Combine(SetDefault(), "shared_rows.dbf")))
                NEXT
                CLOSE DATABASES ALL
                IF linked
                    XunitAssert.True(Dbc.Open(database, FALSE, FALSE, FALSE))
                    Dbc.Select("busy")
                    XunitAssert.NotNull(DbcManager.ActiveDatabase:FindTable("shared_rows"))
                ENDIF
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), "shared_rows.dbf"), "shared_rows", FALSE, FALSE))
                XunitAssert.Equal(2, (INT)FCount())
                XunitAssert.True(Seek(IIF(role == "stage", 101, 1), "shared_rows", "id"))
                XunitAssert.Equal(IIF(role == "stage", "worker1", "original"), (STRING)FieldGet(2))
                XunitAssert.Empty(Directory.GetFiles(SetDefault(), "_SQL*"))
                ALTER TABLE shared_rows ADD COLUMN extra I
                XunitAssert.Equal(3, (INT)FCount())
                DROP TABLE shared_rows
                FOREACH VAR ext IN <STRING>{"dbf", "cdx", "fpt"}
                    XunitAssert.False(File.Exists(Path.Combine(SetDefault(), "shared_rows." + ext)))
                NEXT
            }, FALSE)
            RETURN
    END CLASS
END NAMESPACE
