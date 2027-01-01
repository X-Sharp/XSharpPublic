USING XSharp.TestSupport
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

BEGIN NAMESPACE XSharp.VFP.Tests


    [Xunit.Trait("Suite", "EmbeddedSQL")];
    [Xunit.Trait("Verification", "Durability")];
    PUBLIC CLASS TransactionConcurrencyTests

        PRIVATE CONST SlotSize := 4096 AS INT
        PRIVATE CONST RecordsStart := 3 * SlotSize AS INT

        PRIVATE STATIC METHOD SignHeader(data AS BYTE[], start AS INT) AS VOID
            VAR size := BitConverter.ToInt32(data, start + 4)
            USING VAR sha := System.Security.Cryptography.SHA256.Create()
            System.Array.Copy(sha:ComputeHash(data, start, size), 0, data, start + size, 32)
            RETURN

        PRIVATE STATIC METHOD PutInt(data AS BYTE[], pos AS INT, value AS INT) AS VOID
            System.Array.Copy(BitConverter.GetBytes(value), 0, data, pos, 4)
            RETURN

        PRIVATE STATIC METHOD AddRecord(data AS BYTE[], kind AS INT, flags AS INT) AS BYTE[]
            USING VAR sha := System.Security.Cryptography.SHA256.Create()
            VAR size := IIF(kind == 1, BitConverter.ToInt32(data, RecordsStart), IIF(kind == 4, 20, 12))
            VAR payload := BYTE[]{size}
            IF kind == 1
                // A valid registration repeated after before-images.
                System.Array.Copy(data, RecordsStart + 4, payload, 0, size)
            ELSEIF kind == 4
                PutInt(payload, 8, Int32.MaxValue)
            ENDIF
            PutInt(payload, 0, kind)
            PutInt(payload, 4, flags)
            VAR hash := sha:ComputeHash(payload)
            VAR pair := BYTE[]{64}
            System.Array.Copy(data, 68, pair, 0, 32)
            System.Array.Copy(hash, 0, pair, 32, 32)
            VAR digest := sha:ComputeHash(pair)
            VAR pos := (INT)BitConverter.ToInt64(data, 52)
            VAR result := BYTE[]{pos + size + 36}
            System.Array.Copy(data, result, pos)
            PutInt(result, pos, size)
            System.Array.Copy(payload, 0, result, pos + 4, size)
            System.Array.Copy(hash, 0, result, pos + 4 + size, 32)
            FOR VAR slot := 0 TO 2
                VAR start := slot * SlotSize
                PutInt(result, start + 52, result:Length)
                PutInt(result, start + 60, BitConverter.ToInt32(data, 60) + 1)
                System.Array.Copy(digest, 0, result, start + 68, 32)
                SignHeader(result, start)
            NEXT
            RETURN result

        [Fact];
        PUBLIC METHOD DurableVersionCompatibility() AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateDurablePair()
                VAR signal := Guid.NewGuid():ToString("N")
                USING VAR resume := EventWaitHandle{FALSE, EventResetMode.ManualReset, signal + "go"}
                USING VAR worker := TransactionWorker{"crash-cdx.flush", signal}
                XunitAssert.Equal(73, worker:Finish())
                VAR path := "first_rows.dbf.xs-pending"
                VAR data := File.ReadAllBytes(path)
                VAR original := File.ReadAllBytes("first_rows.dbf")
                VAR marker := "second_rows.dbf.xs-pending"
                VAR stamp := File.ReadAllBytes(marker)
                XunitAssert.Equal(0x434A5358, BitConverter.ToInt32(data, 0))
                XunitAssert.Equal(0x4C4A5358, BitConverter.ToInt32(stamp, 0))
                FOR VAR mode := 1 TO 13
                    VAR bad := (BYTE[])data:Clone()
                    VAR locator := (BYTE[])stamp:Clone()
                    DO CASE
                    CASE mode <= 4
                        // Future major, required feature, DDL, conflicting minor.
                        VAR field := IIF(mode == 1, 8, IIF(mode == 2, 16, IIF(mode == 3, 24, 12)))
                        PutInt(bad, field, 2)
                        SignHeader(bad, 0)
                    CASE mode == 5
                        PutInt(locator, 12, 1)
                        SignHeader(locator, 0)
                    CASE mode == 6
                        bad := AddRecord(data, 300, 0)
                    CASE mode == 7
                        bad := AddRecord(data, 3, 1)
                    CASE mode == 8
                        PutInt(bad, 0, 1481856002)
                    CASE mode == 9
                        PutInt(locator, 44, Int32.MaxValue)
                        SignHeader(locator, 0)
                    CASE mode == 10
                        bad := AddRecord(data, 1, 0)
                    CASE mode == 11
                        bad := AddRecord(data, 4, 0)
                    CASE mode == 12
                        PutInt(locator, 8, 2)
                        SignHeader(locator, 0)
                    OTHERWISE
                        bad := AddRecord(data, 32768, 0)
                    ENDCASE
                    File.WriteAllBytes(path, bad)
                    File.WriteAllBytes(marker, locator)
                    XunitAssert.ThrowsAny<InvalidDataException>({ => DbTransactionManager.RecoverTable("first_rows.dbf") })
                    XunitAssert.Equal<BYTE>(original, File.ReadAllBytes("first_rows.dbf"))
                    XunitAssert.Equal<BYTE>(bad, File.ReadAllBytes(path))
                    XunitAssert.Equal<BYTE>(locator, File.ReadAllBytes(marker))
                NEXT
                File.WriteAllBytes(marker, stamp)
                VAR newer := AddRecord(data, 32768, 1)
                FOR VAR slot := 0 TO 2
                    VAR start := slot * SlotSize
                    PutInt(newer, start + 4, 104)
                    PutInt(newer, start + 12, 1)
                    PutInt(newer, start + 20, 32)
                    PutInt(newer, start + 100, 12345)
                    SignHeader(newer, start)
                NEXT
                File.WriteAllBytes(path, newer)
                FOREACH VAR sidecar IN Directory.GetFiles(Environment.CurrentDirectory, "*.xs-pending")
                    IF !String.Equals(System.IO.Path.GetFileName(sidecar), path, StringComparison.OrdinalIgnoreCase)
                        VAR bytes := File.ReadAllBytes(sidecar)
                        PutInt(bytes, 12, 1)
                        PutInt(bytes, 20, 32)
                        SignHeader(bytes, 0)
                        File.WriteAllBytes(sidecar, bytes)
                    ENDIF
                NEXT
                USING VAR interrupted := TransactionWorker{"crash-Restored.flushed", signal}
                XunitAssert.Equal(73, interrupted:Finish())
                VAR restored := File.ReadAllBytes(path)
                XunitAssert.Equal(1, BitConverter.ToInt32(restored, 12))
                XunitAssert.Equal(12345, BitConverter.ToInt32(restored, 100))
                DbTransactionManager.RecoverTable("second_rows.dbf")
                XunitAssert.Empty(Directory.GetFiles(Environment.CurrentDirectory, "*.xs-pending"))
                USE first_rows SHARED
                XunitAssert.True(Seek(1, "first_rows", "byid"))
                XunitAssert.Equal("original", (STRING)FieldGet(2))
            }, FALSE)
            RETURN

        PRIVATE STATIC METHOD CheckJournalDamage() AS VOID
            VAR path := System.IO.Path.Combine(Environment.CurrentDirectory, "first_rows.dbf.xs-pending")
            VAR data := File.ReadAllBytes(path)
            VAR original := File.ReadAllBytes("first_rows.dbf")
            VAR marker := "second_rows.dbf.xs-pending"
            VAR stamp := File.ReadAllBytes(marker)
            TRY
                VAR extended := Environment.GetEnvironmentVariable("XSHARP_TXN_STRESS") == "1"
                FOR VAR mode := 1 TO IIF(extended, 10, 5)
                    VAR bad := (BYTE[])data:Clone()
                    DO CASE
                    CASE mode == 1
                        bad[1] := 0
                        bad[SlotSize + 1] := 0
                    CASE mode == 2
                        System.Array.Resize<BYTE>(REF bad, bad:Length - 1)
                    CASE mode == 3
                        // A single valid newer generation must prevent fallback.
                        System.Array.Copy(BitConverter.GetBytes(BitConverter.ToInt64(bad, 44) + 1L), 0, bad, 44, 8)
                        SignHeader(bad, 0)
                    CASE mode == 4
                        File.WriteAllBytes(marker, Guid.NewGuid():ToByteArray())
                    CASE mode == 5
                        bad[RecordsStart + 1] := 255
                        bad[RecordsStart + 2] := 255
                        bad[RecordsStart + 3] := 255
                        bad[RecordsStart + 4] := 127
                    CASE mode == 6
                        // Reorder two individually valid participant frames.
                        VAR first := BitConverter.ToInt32(data, RecordsStart) + 36
                        VAR second := BitConverter.ToInt32(data, RecordsStart + first) + 36
                        System.Array.Copy(data, RecordsStart + first, bad, RecordsStart, second)
                        System.Array.Copy(data, RecordsStart, bad, RecordsStart + second, first)
                    CASE mode == 7
                        System.Array.Resize<BYTE>(REF bad, SlotSize)
                    OTHERWISE
                        // Keep the control checksums valid while altering the entry
                        // count, complete digest or transaction identity.
                        VAR fieldOffset := IIF(mode == 8, 60, IIF(mode == 9, 68, 28))
                        FOR VAR slot := 0 TO IIF(mode == 10, 0, 2)
                            VAR start := slot * SlotSize
                            VAR pos := start + fieldOffset + 1
                            bad[pos] := (BYTE)(255 - bad[pos])
                            SignHeader(bad, start)
                        NEXT
                    ENDCASE
                    File.WriteAllBytes(path, bad)
                    XunitAssert.ThrowsAny<InvalidDataException>({ => DbTransactionManager.RecoverTable("first_rows.dbf") })
                    XunitAssert.Equal<BYTE>(original, File.ReadAllBytes("first_rows.dbf"))
                    XunitAssert.Equal<BYTE>(bad, File.ReadAllBytes(path))
                    XunitAssert.True(File.Exists(marker))
                    File.WriteAllBytes(marker, stamp)
                NEXT
            FINALLY
                File.WriteAllBytes(marker, stamp)
                File.WriteAllBytes(path, data)
            END TRY
            // Two matching independent copies remain sufficient.
            data[2 * SlotSize + 1] := 0
            File.WriteAllBytes(path, data)
            RETURN

        PRIVATE STATIC METHOD CreateDurablePair() AS VOID
            CREATE TABLE first_rows FREE (id I, note M)
            INDEX ON id TAG byid CANDIDATE
            INSERT INTO first_rows VALUES (1, "original")
            CREATE TABLE second_rows FREE (id I)
            INSERT INTO second_rows VALUES (1)
            CLOSE TABLES
            RETURN

        [Theory, InlineData("record"), InlineData("Committed.flushed"), InlineData("cdx.flush")];
        PUBLIC METHOD RecoverAcrossDirectories(point AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateDurablePair()
                VAR folder := Directory.CreateDirectory("peer"):FullName
                VAR peer := Path.Combine(folder, "second_rows.dbf")
                File.Move("second_rows.dbf", peer)
                VAR signal := Guid.NewGuid():ToString("N")
                USING VAR resume := EventWaitHandle{FALSE, EventResetMode.ManualReset, signal + "go"}
                USING VAR worker := TransactionWorker{"crash-" + point, signal}
                XunitAssert.Equal(73, worker:Finish())
                VAR marker := peer + ".xs-pending"
                VAR data := File.ReadAllBytes(marker)
                VAR savedBytes := File.ReadAllBytes("first_rows.dbf")
                File.Copy(marker, "foreign.dbf.xs-pending")
                XunitAssert.ThrowsAny<InvalidDataException>({ => DbTransactionManager.RecoverTable("foreign.dbf") })
                File.Delete("foreign.dbf.xs-pending")
                File.Delete(marker)
                IF point != "Committed.flushed"
                    XunitAssert.ThrowsAny<IOException>({ => DbTransactionManager.RecoverTable("first_rows.dbf") })
                ENDIF
                File.WriteAllBytes(marker, BYTE[]{3})
                XunitAssert.ThrowsAny<InvalidDataException>({ => DbTransactionManager.RecoverTable(peer) })
                XunitAssert.Equal<BYTE>(savedBytes, File.ReadAllBytes("first_rows.dbf"))
                File.WriteAllBytes(marker, data)
                XunitAssert.False(DbTransactionManager.TransactionDurability)
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", peer, "peer_rows", point != "record", TRUE))
                VAR expected := IIF(point == "Committed.flushed", 2, 1)
                XunitAssert.Equal(expected, (INT)FieldGet(1))
                USE first_rows SHARED
                XunitAssert.True(Seek(expected, "first_rows", "byid"))
                XunitAssert.Equal(IIF(expected == 2, "replacement", "original"), (STRING)FieldGet(2))
                XunitAssert.Empty(Directory.GetFiles(Environment.CurrentDirectory, "*.xs-pending*", SearchOption.AllDirectories))
            }, FALSE)
            RETURN

        [Theory, InlineData("prepare.0"), InlineData("prepare.1"), InlineData("initialize"), InlineData("coordinator.moved")];
        PUBLIC METHOD AbandonedDmlPreparation(point AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateDurablePair()
                VAR signal := Guid.NewGuid():ToString("N")
                USING VAR resume := EventWaitHandle{FALSE, EventResetMode.ManualReset, signal + "go"}
                USING VAR worker := TransactionWorker{"crash-" + point, signal}
                XunitAssert.Equal(73, worker:Finish())
                XunitAssert.True(File.Exists("first_rows.dbf.xs-preparing"))
                USE first_rows SHARED
                XunitAssert.True(Seek(1, "first_rows", "byid"))
                XunitAssert.Empty(DbTransactionManager.InspectJournalArtifacts(SetDefault()))
            }, FALSE)
            RETURN

        [Theory, InlineData("coordinator.created"), InlineData("marker.created"), InlineData("Committed.flushed"), InlineData("marker.deleted"), ;
            InlineData("record"), InlineData("header"), InlineData("eof"), InlineData("dbf.flush"), InlineData("cdx.root"), ;
            InlineData("cdx.flush"), InlineData("cleanup"), InlineData("memo.delete"), InlineData("Committed.0"), ;
            InlineData("Committed.1"), InlineData("Committed.2"), InlineData("decision"), InlineData("seal")];
        PUBLIC METHOD DurableCrash(point AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateDurablePair()
                VAR signal := Guid.NewGuid():ToString("N")
                USING VAR resume := EventWaitHandle{FALSE, EventResetMode.ManualReset, signal + "go"}
                IF point == "cdx.flush"
                    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", "first_rows.dbf", "observing", TRUE, TRUE))
                    DbGoTop()
                    XunitAssert.Equal(1, (INT)FieldGet(1))
                ENDIF
                USING VAR worker := TransactionWorker{"crash-" + point, signal}
                XunitAssert.Equal(73, worker:Finish())
                TRY
                    IF point == "Committed.0"
                        // One newer copy and two old copies are ambiguous. Leave
                        // this isolated fixture untouched for manual recovery.
                        XunitAssert.ThrowsAny<InvalidDataException>({ => DbTransactionManager.RecoverTable("first_rows.dbf") })
                        XunitAssert.True(File.Exists("first_rows.dbf.xs-pending"))
                        XunitAssert.True(File.Exists("second_rows.dbf.xs-pending"))
                        RETURN
                    ENDIF
                    IF point == "marker.deleted" .OR. point == "marker.created"
                        DbTransactionManager.RecoverTable("first_rows.dbf")
                    ENDIF
                    IF point == "Committed.flushed" .OR. point == "header"
                        CheckJournalDamage()
                    ENDIF
                    IF point == "record"
                        VAR journal := Path.Combine(Environment.CurrentDirectory, "first_rows.dbf.xs-pending")
                        VAR data := File.ReadAllBytes(journal)
                        VAR damaged := (BYTE[])data:Clone()
                        damaged[damaged:Length] := (BYTE)(255 - damaged[damaged:Length])
                        File.WriteAllBytes(journal, damaged)
                        TRY
                            DbTransactionManager.RecoverTable("first_rows.dbf")
                            THROW Exception{"Corrupt journal accepted"}
                        CATCH AS InvalidDataException
                            XunitAssert.True(File.Exists("first_rows.dbf.xs-pending"))
                        FINALLY
                            File.WriteAllBytes(journal, data)
                        END TRY
                    ELSEIF point == "dbf.flush"
                        File.Move("first_rows.fpt", "held.fpt")
                        TRY
                            DbTransactionManager.RecoverTable("first_rows.dbf")
                            THROW Exception{"Missing memo file accepted"}
                        CATCH AS FileNotFoundException
                            XunitAssert.True(File.Exists("second_rows.dbf.xs-pending"))
                        FINALLY
                            File.Move("held.fpt", "first_rows.fpt")
                        END TRY
                    ENDIF
                    IF point == "cdx.flush"
                        FOR VAR attempt := 1 TO 2
                            USING VAR recovery := TransactionWorker{"crash-recover", signal, attempt == 1}
                            XunitAssert.Equal(73, recovery:Finish())
                        NEXT
                    ENDIF
                    IF point == "eof"
                        USING VAR owner := TransactionWorker{"pause-recovery", signal}
                        owner:WaitReady()
                        TRY
                            XunitAssert.ThrowsAny<IOException>({ => DbTransactionManager.RecoverTable("first_rows.dbf") })
                            XunitAssert.True(File.Exists("first_rows.dbf.xs-pending"))
                        FINALLY
                            resume:Set()
                        END TRY
                        XunitAssert.Equal(0, owner:Finish())
                    ENDIF
                    IF point == "cdx.flush"
                        // An existing read-only reader with durability off recovers on access.
                        XunitAssert.True(RuntimeState.DataSession:CurrentWorkarea:GoTop(), RuntimeState.LastRddError?:ToString())
                        XunitAssert.Equal(1, (INT)FieldGet(1))
                        DbCloseArea()
                    ENDIF
                    VAR committed := point == "memo.delete" .OR. point == "cleanup" .OR. point:StartsWith("Committed.") .OR. point == "marker.deleted"
                    VAR expected := IIF(committed, 2, 1)
                    FOREACH VAR name IN <STRING>{"second_rows", "first_rows"}
                        XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), name + ".dbf"), name, point != "cdx.root", FALSE))
                        XunitAssert.Equal(IIF(committed, 2, 1), (INT)RecCount())
                        IF committed
                            DbGoTo(2)
                            XunitAssert.Equal(3, (INT)FieldGet(1))
                            XunitAssert.Equal(name == "second_rows", Deleted())
                        ENDIF
                        DbGoTop()
                        XunitAssert.Equal(expected, (INT)FieldGet(1))
                    NEXT
                    XunitAssert.Equal(committed, Seek(3, "first_rows", "byid"))
                    XunitAssert.True(Seek(expected, "first_rows", "byid"))
                    XunitAssert.Equal(IIF(committed, "replacement", "original"), (STRING)FieldGet(2))
                    CLOSE TABLES
                    DbTransactionManager.RecoverTable("first_rows.dbf")
                    XunitAssert.Empty(Directory.GetFiles(Environment.CurrentDirectory, "*.xs-pending"))
                FINALLY
                    DbTransactionManager.TransactionDurability := FALSE
                END TRY
            }, FALSE)
            RETURN

        [Theory, InlineData("decision", FALSE), InlineData("Committed.flushed", TRUE)];
        PUBLIC METHOD DurableCascadeCrash(point AS STRING, committed AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiCatalog()
                CREATE TABLE rp (id I PRIMARY KEY)
                INSERT INTO rp VALUES (1)
                CREATE TABLE rc (pid I REFERENCES rp, seq I)
                INSERT INTO rc VALUES (1, 1)
                INSERT INTO rc VALUES (1, 2)
                DELETE FROM rc WHERE seq = 2
                CLOSE DATABASES ALL
                CLOSE TABLES
                VAR signal := Guid.NewGuid():ToString("N")
                USING VAR resume := EventWaitHandle{FALSE, EventResetMode.ManualReset, signal + "go"}
                USING VAR worker := TransactionWorker{"cascade-" + point, signal}
                XunitAssert.Equal(73, worker:Finish())
                XunitAssert.True(File.Exists("rc.dbf.xs-pending"))
                XunitAssert.True(File.Exists("rp.dbf.xs-pending"))
                DbTransactionManager.RecoverTable("rp.dbf")
                XunitAssert.True(Dbc.Open(Path.Combine(SetDefault(), "cascade_catalog.dbc"), FALSE, FALSE, FALSE))
                Dbc.Select("cascade_catalog")
                USE rp
                VAR expected := IIF(committed, 2, 1)
                XunitAssert.True(Seek(expected, "rp", "id"))
                USE rc
                FOR VAR row := 1 TO 2
                    DbGoTo(row)
                    XunitAssert.Equal(expected, (INT)FieldGet(1))
                    XunitAssert.Equal(!committed .AND. row == 2, Deleted())
                NEXT
                XunitAssert.Empty(DbTransactionManager.InspectJournalArtifacts(SetDefault()))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD IndependentProcessesSerializeRelatedCommits() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR signal := "XSharp" + Guid.NewGuid():ToString("N")
                USING VAR startCommit := EventWaitHandle{FALSE, EventResetMode.ManualReset, signal + "go"}
                USING VAR setup := TransactionWorker{"setup", signal}
                XunitAssert.Equal(0, setup:Finish())
                USING VAR parent := TransactionWorker{"parent", signal}
                // Stage separately so a transient CDX read conflict cannot preempt the commit race.
                parent:WaitReady()
                USING VAR child := TransactionWorker{"child", signal, TRUE}
                child:WaitReady()
                startCommit:Set()
                VAR first := parent:Finish()
                VAR second := child:Finish()
                XunitAssert.True((first == 0 .AND. second == 2) .OR. (first == 2 .AND. second == 0))
                DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), "ri_parent.dbf"), "verify_parent", FALSE, FALSE)
                DbGoTo(1)
                XunitAssert.Equal(first == 0, Deleted())
                DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), "ri_child.dbf"), "verify_child", FALSE, FALSE)
                XunitAssert.Equal(IIF(second == 0, 1, 0), (INT)RecCount())
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD TerminationBeforePublicationReleasesProtection() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE shared_rows FREE (id I, note M)
                INDEX ON id TAG id CANDIDATE
                INSERT INTO shared_rows VALUES (1, "original")
                CLOSE TABLES
                VAR signal := "XSharp" + Guid.NewGuid():ToString("N")
                USING VAR startCommit := EventWaitHandle{FALSE, EventResetMode.ManualReset, signal + "go"}
                VAR writer := TransactionWorker{"stage", signal}
                TRY
                    writer:WaitReady()
                    USING VAR reader := TransactionWorker{"observe", signal}
                    XunitAssert.Equal(0, reader:Finish())
                FINALLY
                    writer:Dispose()
                END TRY
                DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), "shared_rows.dbf"), "verify_rows", TRUE, FALSE)
                XunitAssert.True(DbRLock(1))
                XunitAssert.True(Seek(1, "verify_rows", "id"))
                XunitAssert.Equal("original", (STRING)FieldGet(2))
                XunitAssert.False(Seek(101, "verify_rows", "id"))
            }, FALSE)
            RETURN

        [Theory, InlineData(2), InlineData(4), InlineData(8)];
        PUBLIC METHOD IndependentWritersRebaseIndexesAndPreserveMemos(count AS INT) AS VOID
            IF count > 2 .AND. Environment.GetEnvironmentVariable("XSHARP_TXN_STRESS") != "1"
                RETURN
            ENDIF
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE shared_rows FREE (id I, note M)
                INDEX ON id TAG id CANDIDATE
                FOR VAR row := 1 TO count
                    INSERT INTO shared_rows VALUES (row, "original")
                NEXT
                CLOSE TABLES
                VAR signal := "XSharp" + Guid.NewGuid():ToString("N")
                USING VAR startCommit := EventWaitHandle{FALSE, EventResetMode.ManualReset, signal + "go"}
                VAR writers := List<TransactionWorker>{}
                TRY
                    FOR VAR row := 1 TO count
                        writers:Add(TransactionWorker{"writer" + row:ToString(), signal, row % 2 == 0})
                    NEXT
                    FOREACH VAR writer IN writers
                        writer:WaitReady()
                    NEXT
                    startCommit:Set()
                    FOREACH VAR writer IN writers
                        XunitAssert.Equal(0, writer:Finish())
                    NEXT
                FINALLY
                    FOREACH VAR writer IN writers
                        writer:Dispose()
                    NEXT
                END TRY
                DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), "shared_rows.dbf"), "verify_rows", FALSE, FALSE)
                FOR VAR row := 1 TO count
                    XunitAssert.True(Seek(100 + row, "verify_rows", "id"))
                    XunitAssert.Equal("worker" + row:ToString(), (STRING)FieldGet(2))
                    XunitAssert.False(Seek(row, "verify_rows", "id"))
                NEXT
            }, FALSE)
            RETURN


        [Theory, InlineData(FALSE, FALSE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD RetainedLocksExpireAcrossAliases(commitChanges AS LOGIC, fileLock AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR tablePath := Path.Combine(SetDefault(), "owner.dbf")
                CREATE TABLE owner FREE (id I)
                INSERT INTO owner VALUES (1)
                DbCloseArea("owner")
                DbUseArea(TRUE, "DBFVFP", tablePath, "borrower", TRUE, FALSE)
                DbUseArea(TRUE, "DBFVFP", tablePath, "owner", TRUE, FALSE)
                XunitAssert.True(MakeTransactable("owner"))
                VAR session := RuntimeState.DataSession
                VAR observer := DataSession{"lock observer"}
                VAR tries := RuntimeState.LockTries
                TRY
                    RuntimeState.LockTries := 1
                    BEGIN TRANSACTION
                        DbGoTo(1)
                        IF fileLock
                            XunitAssert.True(Flock())
                        ELSE
                            XunitAssert.True(DbRLock())
                        ENDIF
                        FieldPut(1, 2)
                        DbUnlock()
                        IF fileLock
                            XunitAssert.True(Flock())
                            DbUnlock()
                        ENDIF
                        DbSelectArea("borrower")
                        XunitAssert.True(DbRLock(1))
                        RuntimeState.SetDataSession(observer)
                        DbUseArea(TRUE, "DBFVFP", tablePath, "observer", TRUE, FALSE)
                        XunitAssert.False(DbRLock(1))
                        RuntimeState.SetDataSession(session)
                        XunitAssert.True(DbCloseArea("owner"))
                    IF commitChanges
                        END TRANSACTION
                    ELSE
                        ROLLBACK
                    ENDIF
                    DbSelectArea("borrower")
                    // Reacquiring the same record is explicit. Protection borrowed
                    // from an unlocked FLOCK only lasts for this transaction.
                    VAR retained := commitChanges .AND. !fileLock
                    XunitAssert.Equal(retained, IsRLocked(1))
                    RuntimeState.SetDataSession(observer)
                    IF retained
                        XunitAssert.False(DbRLock(1))
                        RuntimeState.SetDataSession(session)
                        XunitAssert.True(DbUnlock())
                        RuntimeState.SetDataSession(observer)
                    ENDIF
                    XunitAssert.True(DbRLock(1))
                    DbGoTo(1)
                    XunitAssert.Equal(IIF(commitChanges, 2, 1), (INT)FieldGet(1))
                    RuntimeState.SetDataSession(session)
                    XunitAssert.False(DbRLock(1))
                FINALLY
                    RuntimeState.SetDataSession(observer)
                    observer:CloseAll()
                    RuntimeState.SetDataSession(session)
                    RuntimeState.LockTries := tries
                END TRY
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE, TRUE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE), InlineData(FALSE, FALSE)];
        PUBLIC METHOD ReopenPreservesOriginalSharingMode(initialShared AS LOGIC, requestedShared AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE parked_rows FREE (id I)
                INSERT INTO parked_rows VALUES (1)
                VAR tablePath := (STRING)DbInfo(DBI_FULLPATH)
                DbCloseArea()
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "original", initialShared, FALSE))
                XunitAssert.True(MakeTransactable())
                BEGIN TRANSACTION
                    DbGoTo(1)
                    XunitAssert.True(DbRLock())
                    FieldPut(1, 2)
                    XunitAssert.True(DbCloseArea("original"))
                    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "reopened", requestedShared, FALSE))
                    XunitAssert.Equal(initialShared, (LOGIC)DbInfo(DBI_SHARED))
                    DbGoTo(1)
                    XunitAssert.Equal(2, (INT)FieldGet(1))
                ROLLBACK
                DbGoTo(1)
                XunitAssert.Equal(1, (INT)FieldGet(1))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD FailedExclusiveReopenPreservesSharedOwner() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE protected_rows FREE (id I)
                INSERT INTO protected_rows VALUES (1)
                VAR tablePath := (STRING)DbInfo(DBI_FULLPATH)
                DbCloseArea()
                DbUseArea(TRUE, "DBFVFP", tablePath, "original", TRUE, FALSE)
                XunitAssert.True(MakeTransactable())
                BEGIN TRANSACTION
                    DbGoTo(1)
                    XunitAssert.True(DbRLock())
                    FieldPut(1, 2)
                    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "reader", TRUE, TRUE))
                    XunitAssert.True(DbCloseArea("original"))
                    TRY
                        DbUseArea(TRUE, "DBFVFP", tablePath, "denied", FALSE, FALSE)
                    CATCH ex AS Error
                        XunitAssert.True(ex:SubCode != 0)
                    END TRY
                    XunitAssert.False(Used("denied"))
                    DbSelectArea("reader")
                    DbGoTo(1)
                    XunitAssert.Equal(2, (INT)FieldGet(1))
                END TRANSACTION
                DbCloseArea("reader")
                DbUseArea(TRUE, "DBFVFP", tablePath, "checkrow", FALSE, FALSE)
                DbGoTo(1)
                XunitAssert.Equal(2, (INT)FieldGet(1))
            }, FALSE)
            RETURN
    END CLASS

END NAMESPACE
