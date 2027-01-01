USING System
USING System.IO
USING System.Collections.Generic
USING System.Threading
USING XSharp.RDD

#include "FoxProSql.xh"

FUNCTION Start(args AS STRING[]) AS INT STRICT
    TRY
        VAR expected := Environment.GetEnvironmentVariable("XSHARP_SQL_EXPECTED")
        VAR actual := IIF(Environment.Version:Major == 4, "net47", "net" + Environment.Version:Major:ToString() + ".0")
        actual += "|" + TYPEOF(DbTransactionManager):Assembly:GetName():Version:ToString()
        IF !String.IsNullOrEmpty(expected) .AND. expected != actual
            THROW InvalidOperationException{"Expected " + expected + ", loaded " + actual}
        ENDIF
        VAR parameters := List<STRING>{args}
        RETURN Run(parameters[0], parameters[1], parameters[2])
    CATCH failure AS Exception
        Console.Error.WriteLine(failure)
        RETURN 1
    END TRY

FUNCTION Run(role AS STRING, directory AS STRING, signal AS STRING) AS INT
    SetDefault(directory)
    RddSetDefault("DBFVFP")
    RuntimeState.SetValue(Set.AutoOpen, TRUE)
    RuntimeState.SetValue(Set.FoxLock, TRUE)
    IF role:StartsWith("fixture-")
        RETURN CaptureJournal(role)
    ENDIF
    IF role == "sql-constraints"
        RETURN CheckConstraints()
    ENDIF
    IF role == "sql-parser" .OR. role == "sql-resources"
        RETURN RunSqlChecks(role, directory)
    ENDIF
    USING VAR ready := EventWaitHandle.OpenExisting(signal + role + "ready")
    USING VAR startCommit := EventWaitHandle.OpenExisting(signal + "go")
    IF !String.IsNullOrEmpty(Environment.GetEnvironmentVariable("XSHARP_SQL_PEER")) .AND. ;
            (role:StartsWith("mix-write") .OR. role == "publish" .OR. role == "restore" .OR. role == "wait")
        DbTransactionManager.TransactionDurability := TRUE
    ENDIF
    IF role:StartsWith("ddl-")
        RETURN RunSchema(role:Substring(4), directory, ready, startCommit)
    ENDIF
    IF role:StartsWith("mix-")
        RETURN RunMixed(role, directory, signal, ready, startCommit)
    ENDIF
    IF role:StartsWith("crash-") .OR. role:StartsWith("cascade-") .OR. role == "pause-recovery"
        DbTransactionManager.TransactionDurability := TRUE
        VAR durable := TYPEOF(DbTransactionManager):Assembly:GetType("XSharp.RDD.DurableUndo", TRUE)
        VAR onStep := (Action<STRING>){step =>
            IF role == "pause-recovery" .AND. step == "recover"
                ready:Set()
                IF !startCommit:WaitOne(30000)
                    THROW TimeoutException{"Recovery timed out"}
                ENDIF
            ENDIF
            IF role == "crash-" + step .OR. role == "cascade-" + step
                Environment.Exit(73)
            ENDIF
        }
        durable:GetMethod("SetProbe", System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Static):Invoke(NULL, <OBJECT>{onStep})
        IF role:StartsWith("cascade-")
            IF !Dbc.Open(Path.Combine(directory, "cascade_catalog.dbc"), FALSE, FALSE, FALSE)
                THROW IOException{"Cannot open cascade fixture"}
            ENDIF
            Dbc.Select("cascade_catalog")
            VAR db := DbcManager.ActiveDatabase
            db:FindTable("rc"):Relations[0]:RIInfo := "CCR"
            FOREACH VAR aliasName IN <STRING>{"rc", "rp"}
                VAR properties := db:FindTable(aliasName):Properties
                properties:Add(DatabasePropertyType.UpdateTrigger, "__ri_update_" + aliasName + "()")
                properties:Add(DatabasePropertyType.InsertTrigger, "__ri_insert_" + aliasName + "()")
                IF !DbUseArea(TRUE, "DBFVFP", Path.Combine(directory, aliasName + ".dbf"), aliasName, FALSE, FALSE)
                    THROW IOException{"Cannot open " + aliasName}
                ENDIF
            NEXT
            BEGIN TRANSACTION
                DbSelectArea("rc")
                DbGoTo(2)
                DbRecall()
                UPDATE rp SET id = 2 WHERE id = 1
            END TRANSACTION
            RETURN 1
        ENDIF
        IF role == "crash-recover" .OR. role == "crash-Restored.flushed" .OR. role == "pause-recovery"
            DbTransactionManager.RecoverTable("first_rows.dbf")
            RETURN IIF(role == "pause-recovery", 0, 1)
        ENDIF
    ENDIF
    IF role:StartsWith("crash-") .OR. role == "wait" .OR. role == "publish" .OR. role == "restore" .OR. role == "recover"
        FOREACH VAR name IN <STRING>{"first_rows", "second_rows"}
            VAR folder := IIF(name == "second_rows" .AND. System.IO.Directory.Exists(Path.Combine(directory, "peer")), Path.Combine(directory, "peer"), directory)
            IF !DbUseArea(TRUE, "DBFVFP", Path.Combine(folder, name + ".dbf"), name, TRUE, FALSE) .OR. !MakeTransactable()
                THROW Exception{"Cannot open " + name}
            ENDIF
        NEXT
        BEGIN TRANSACTION
            UPDATE first_rows SET id = 2, note = "replacement" WHERE id = 1
            UPDATE second_rows SET id = 2 WHERE id = 1
        IF role:StartsWith("crash-")
            BEGIN TRANSACTION
                INSERT INTO first_rows VALUES (3, "appended")
                INSERT INTO second_rows VALUES (3)
                DELETE FROM second_rows WHERE id = 3
            END TRANSACTION
        ENDIF
        IF role == "wait"
            ready:Set()
            END TRANSACTION
            CLOSE TABLES
            RETURN 0
        ENDIF
        VAR journal := TYPEOF(DBFVFP):Assembly:GetType("XSharp.RDD.DbCommitJournal", TRUE)
        VAR hook := journal:GetMethod("SetStorageFault", System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Static)
        VAR pause := (Action){ =>
            ready:Set()
            IF !startCommit:WaitOne(30000)
                THROW TimeoutException{"Publication timed out"}
            ENDIF
        }
        VAR inspect := (Action<STRING, STRING>){op, fileName =>
            IF role:StartsWith("crash-") .AND. role == "crash-" + op
                Environment.Exit(73)
            ENDIF
            IF !role:StartsWith("crash-") .AND. op == "capture" .AND. String.Equals(Path.GetFileName(fileName), "second_rows.dbf", StringComparison.OrdinalIgnoreCase)
                IF role == "publish"
                    pause:Invoke()
                ELSE
                    THROW IOException{"Interrupt publication"}
                ENDIF
            ELSEIF op == "restore"
                IF role == "recover"
                    THROW IOException{"Interrupt restoration"}
                ENDIF
                pause:Invoke()
            ENDIF
        }
        hook:Invoke(NULL, <OBJECT>{inspect})
        TRY
            END TRANSACTION
        CATCH failure AS Exception
            IF role == "publish" .OR. !failure:ToString():Contains("Interrupt publication")
                THROW
            ENDIF
        FINALLY
            hook:Invoke(NULL, <OBJECT>{NULL})
        END TRY
        IF role == "recover"
            IF DbTransactionManager.LastOutcome != DbTransactionOutcome.RecoveryPending
                THROW Exception{"Expected recovery pending"}
            ENDIF
            pause:Invoke()
            ROLLBACK
        ENDIF
        CLOSE TABLES
        RETURN 0
    ENDIF
    IF role:StartsWith("hold-")
        RuntimeState.LockTries := 1
        IF !DbUseArea(TRUE, "DBFVFP", Path.Combine(directory, "shared_rows.dbf"), "shared_rows", TRUE, FALSE)
            THROW Exception{"Cannot open lock target"}
        ENDIF
        VAR locked := IIF(role == "hold-file", Flock(), RLock(IIF(role == "hold-header", "0", "1"), "shared_rows"))
        IF !locked
            THROW Exception{"Cannot acquire " + role}
        ENDIF
        ready:Set()
        IF !startCommit:WaitOne(30000)
            THROW TimeoutException{"Lock owner timed out"}
        ENDIF
        DbUnlock()
        CLOSE TABLES
        RETURN 0
    ENDIF
    IF role == "stage" .OR. role == "observe" .OR. role:StartsWith("writer")
        ErrorBlock({|err| FailWorker(err)})
        IF !DbUseArea(TRUE, "DBFVFP", Path.Combine(directory, "shared_rows.dbf"), "shared_rows", TRUE, FALSE)
            THROW Exception{"Cannot open shared table"}
        ENDIF
        IF role == "observe"
            // Only the observer expects immediate lock failure. Writers share the FPT header.
            RuntimeState.LockTries := 1
            DbGoTo(1)
            IF (INT)FieldGet(1) != 1 .OR. DbRLock(1)
                THROW Exception{"Uncommitted row visible or lock lost"}
            ENDIF
            RETURN 0
        ENDIF
        VAR row := IIF(role == "stage", 1, Int32.Parse(role:Substring(6)))
        MakeTransactable()
        BEGIN TRANSACTION
        DbGoTo(row)
        IF !DbRLock()
            THROW Exception{"Cannot lock row"}
        ENDIF
        FieldPut(1, row + 100)
        FieldPut(2, "worker" + row:ToString())
        DbUnlock()
        ready:Set()
        IF !startCommit:WaitOne(30000)
            THROW TimeoutException{"Timed out waiting for coordinator"}
        ENDIF
        END TRANSACTION
        CLOSE TABLES
        RETURN 0
    ENDIF
    VAR database := Path.Combine(directory, "ri_test.dbc")
    IF role == "setup"
        IF !Dbc.Create(database) .OR. !Dbc.Open(database, FALSE, FALSE, FALSE)
            THROW Exception{"Cannot create process test database"}
        ENDIF
        Dbc.Select("ri_test")
        CREATE TABLE ri_parent (id C(8) PRIMARY KEY)
        INSERT INTO ri_parent VALUES ("one")
        CREATE TABLE ri_child (id I PRIMARY KEY, parent_id C(5) NULL REFERENCES ri_parent)
        CLOSE DATABASES ALL
        RETURN 0
    ENDIF
    IF !Dbc.Open(database, TRUE, TRUE, FALSE)
        THROW Exception{"Cannot open process test database"}
    ENDIF
    VAR parent := DbcManager.ActiveDatabase:FindTable("ri_parent")
    parent:Properties:Add(DatabasePropertyType.DeleteTrigger, "__ri_delete_ri_parent()")
    VAR child := DbcManager.ActiveDatabase:FindTable("ri_child")
    child:Relations[0]:RIInfo := "RRR"
    child:Properties:Add(DatabasePropertyType.InsertTrigger, "__ri_insert_ri_child()")
    VAR tableName := "ri_" + role
    IF !DbUseArea(TRUE, "DBFVFP", Path.Combine(directory, tableName + ".dbf"), tableName, TRUE, FALSE)
        THROW Exception{"Cannot open " + tableName}
    ENDIF
    BEGIN TRANSACTION
        IF role == "parent"
            DELETE FROM ri_parent WHERE id = "one"
        ELSE
            INSERT INTO ri_child VALUES (1, "one")
        ENDIF
    ready:Set()
    IF !startCommit:WaitOne(30000)
        THROW TimeoutException{"Timed out waiting for coordinator"}
    ENDIF
    LOCAL result := 0 AS INT
    TRY
        END TRANSACTION
        Console.WriteLine(role + " committed")
    CATCH failure AS Error
        Console.WriteLine(role + " rejected: " + failure:Message)
        IF (role == "child" .AND. failure:SubCode == 1539u) .OR. ;
                (role == "parent" .AND. failure:Message:Contains("Delete restrict"))
            result := 2
        ELSE
            THROW
        ENDIF
    END TRY
    IF TxnLevel() != 0
        THROW Exception{"Transaction did not finish"}
    ENDIF
    CLOSE DATABASES ALL
    RETURN result

STATIC FUNCTION RunMixed(role AS STRING, directory AS STRING, signal AS STRING, ready AS EventWaitHandle, start AS EventWaitHandle) AS INT
    ErrorBlock({|err| FailWorker(err)})
    VAR parts := List<STRING>{role:Split(c'-')}
    VAR reader := parts[1] == "read"
    VAR slot := Int32.Parse(parts[2])
    VAR seed := Int32.Parse(parts[3])
    VAR rounds := Int32.Parse(parts[4])
    VAR randomizer := Random{seed * 100 + slot}
    AppContext.SetSwitch(XSharp.VFP.EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, seed % 2 == 0)
    USING VAR progress := EventWaitHandle.OpenExisting(signal + role + "progress")
    USING VAR done := EventWaitHandle.OpenExisting(signal + "done")
    FOREACH VAR name IN <STRING>{"mix_a", "mix_b"}
        IF !DbUseArea(TRUE, "DBFVFP", Path.Combine(directory, name + ".dbf"), name, TRUE, reader) .OR. (!reader .AND. !MakeTransactable())
            THROW Exception{"Cannot open " + name}
        ENDIF
    NEXT
    LOCAL completed := 0 AS INT
    LOCAL conflicts := 0 AS INT
    TRY
        IF reader
            CheckPair(slot, 0)
        ENDIF
        ready:Set()
        IF !start:WaitOne(30000)
            THROW TimeoutException{"Workers did not start"}
        ENDIF
        DO WHILE IIF(reader, !done:WaitOne(0) .OR. completed < 5, completed < rounds)
            VAR step := completed + 1
            TRY
                IF reader
                    CheckPair(slot, randomizer:Next(4))
                ELSE
                    BEGIN TRANSACTION
                        VAR first := randomizer:Next(2) == 0
                        UpdatePair(IIF(first, "mix_a", "mix_b"), slot, step)
                        UpdatePair(IIF(first, "mix_b", "mix_a"), slot, step)
                    IF step % 5 == 0
                        ROLLBACK
                    ELSE
                        END TRANSACTION
                    ENDIF
                ENDIF
                completed++
                progress:Set()
            CATCH failure AS Error
                IF failure:GenCode != Gencode.EG_LOCK_ERROR .OR. (!reader .AND. TxnLevel() == 0 .AND. DbTransactionManager.LastOutcome != DbTransactionOutcome.RolledBack)
                    THROW
                ENDIF
                IF TxnLevel() > 0
                    ROLLBACK
                ENDIF
                conflicts++
                Thread.Sleep(1)
            END TRY
        ENDDO
        IF TxnLevel() != 0 .OR. DbTransactionManager.CleanupPending
            THROW Exception{"Unfinished transaction"}
        ENDIF
        CLOSE TABLES
    FINALLY
        Console.Error.WriteLine(i"{role} completed={completed} conflicts={conflicts} level={TxnLevel()} outcome={DbTransactionManager.LastOutcome}")
    END TRY
    RETURN 0

STATIC FUNCTION FailWorker(failure AS OBJECT) AS USUAL
    IF failure IS Exception VAR error
        THROW error
    ENDIF
    THROW Exception{"Unexpected worker failure"}

STATIC FUNCTION UpdatePair(aliasName AS STRING, slot AS INT, step AS INT) AS VOID
    DbSelectArea(aliasName)
    VAR rdd := RuntimeState.DataSession:CurrentWorkarea
    RuntimeState.LastRddError := NULL
    IF !rdd:GoTo((DWORD)slot) .OR. !DbRLock() .OR. !rdd:PutValue(2, step) .OR. ;
        !rdd:PutValue(3, slot:ToString() + "/" + step:ToString()) .OR. !DbUnlock()
        THROW RuntimeState.LastRddError ?? Exception{"Could not stage " + aliasName}
    ENDIF
    RETURN

STATIC FUNCTION CheckPair(slot AS INT, variant AS INT) AS VOID
    TRY
        SWITCH variant
        CASE 0
            SELECT a.id, a.rev, b.rev AS otherrev, a.note, b.note AS othernote FROM (SELECT id, rev, note FROM mix_a WHERE id = slot) a ;
                JOIN (SELECT id, rev, note FROM mix_b WHERE id = slot) b ON a.id = b.id WHERE a.id = slot INTO CURSOR snapshot_rows
        CASE 1
            SELECT a.id, a.rev, b.rev AS otherrev, a.note, b.note AS othernote FROM (SELECT id, rev, note FROM mix_a WHERE id = slot) a ;
                LEFT JOIN (SELECT id, rev, note FROM mix_b WHERE id = slot) b ON a.id = b.id WHERE a.id = slot INTO CURSOR snapshot_rows
        CASE 2
            SELECT a.id, a.rev, b.rev AS otherrev, a.note, b.note AS othernote FROM (SELECT id, rev, note FROM mix_a WHERE id = slot) a, (SELECT id, rev, note FROM mix_b WHERE id = slot) b ;
                WHERE a.id = slot AND b.id = slot AND EXISTS (SELECT x.id FROM mix_b x WHERE x.id = a.id) INTO CURSOR snapshot_rows
        OTHERWISE
            SELECT a.id, a.rev, b.rev AS otherrev, a.note, b.note AS othernote FROM (SELECT id, rev, note FROM mix_b WHERE id = slot) b ;
                JOIN (SELECT id, rev, note FROM mix_a WHERE id = slot) a ON a.id = b.id WHERE b.id = slot INTO CURSOR snapshot_rows
        END SWITCH
        VAR rev := (INT)FieldGet(2)
        VAR expected := slot:ToString() + "/" + rev:ToString()
        IF RecCount() != 1 .OR. (INT)FieldGet(1) != slot .OR. (INT)FieldGet(3) != rev .OR. ;
            (rev != 0 .AND. rev % 5 == 0) .OR. (STRING)FieldGet(4) != expected .OR. (STRING)FieldGet(5) != expected
            THROW Exception{i"Inconsistent snapshot for slot {slot}, revision {rev}, query {variant}"}
        ENDIF
    FINALLY
        IF Used("snapshot_rows")
            DbCloseArea("snapshot_rows")
        ENDIF
    END TRY
    RETURN

STATIC FUNCTION RunSchema(spec AS STRING, folder AS STRING, ready AS EventWaitHandle, resume AS EventWaitHandle) AS INT
    VAR flags := System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Static
    VAR onStep := (Action<STRING>){step =>
        IF spec == "alter-pause" .AND. step == "prepare.1"
            ready:Set()
            IF !resume:WaitOne(30000)
                THROW TimeoutException{"Preparation timed out"}
            ENDIF
            Environment.Exit(73)
        ENDIF
        IF spec:EndsWith("-" + step, StringComparison.Ordinal)
            Environment.Exit(73)
        ENDIF
    }
    VAR storage := (Action<STRING, STRING>){step, path => onStep:Invoke(step)}
    TYPEOF(DbTransactionManager):Assembly:GetType("XSharp.RDD.DurableUndo", TRUE):GetMethod("SetProbe", flags):Invoke(NULL, <OBJECT>{onStep})
    Type.GetType("XSharp.Data.Sql.SqlTableFileSwap, XSharp.Data", TRUE):GetField("Fault", flags):SetValue(NULL, storage)
    TYPEOF(DbcManager):GetField("CatalogFault", flags):SetValue(NULL, storage)
    IF spec:StartsWith("restore-")
        DbTransactionManager.RecoverTable(Path.Combine(folder, "ddlrows.dbf"))
        RETURN 2
    ENDIF
    DbTransactionManager.TransactionDurability := TRUE
    IF File.Exists(Path.Combine(folder, "ddltest.dbc"))
        IF !Dbc.Open(Path.Combine(folder, "ddltest.dbc"), FALSE, FALSE, FALSE)
            THROW IOException{"Cannot open catalog"}
        ENDIF
        Dbc.Select("ddltest")
    ENDIF
    DO CASE
    CASE spec:StartsWith("drop-")
        DROP TABLE ddlrows
    CASE spec:StartsWith("create-")
        CREATE TABLE ddlrows FREE (other I UNIQUE, body M)
    CASE spec:StartsWith("new-")
        CREATE TABLE newtable (id I PRIMARY KEY, body M)
    CASE spec:StartsWith("select-")
        CREATE CURSOR srcrows (id I)
        INSERT INTO srcrows VALUES (9)
        SetSafety(FALSE)
        SELECT id FROM srcrows INTO TABLE ddlrows
    OTHERWISE
        ALTER TABLE ddlrows ADD COLUMN extra I
    ENDCASE
    RETURN 2

// Only the explicit fixture capture command supplies an empty directory.
STATIC FUNCTION CaptureJournal(role AS STRING) AS INT
    IF Directory.GetFileSystemEntries(Environment.CurrentDirectory):Length != 0
        THROW IOException{"Fixture capture requires an empty directory"}
    ENDIF
    VAR durable := TYPEOF(DbTransactionManager):Assembly:GetType("XSharp.RDD.DurableUndo", TRUE)
    VAR stopAt := IIF(role == "fixture-preparation", "prepare.0", "decision")
    VAR probe := (Action<STRING>){step =>
        IF step == stopAt
            Environment.Exit(73)
        ENDIF
    }
    durable:GetMethod("SetProbe", System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Static):Invoke(NULL, <OBJECT>{probe})
    IF role == "fixture-ddl"
        DbTransactionManager.TransactionDurability := TRUE
        CREATE TABLE fixture FREE (id I)
    ELSE
        CREATE TABLE fixture FREE (id I)
        INSERT INTO fixture VALUES (1)
        IF !MakeTransactable()
            THROW InvalidOperationException{"Could not enroll fixture"}
        ENDIF
        DbTransactionManager.TransactionDurability := TRUE
        BEGIN TRANSACTION
            UPDATE fixture SET id = 2 WHERE id = 1
        END TRANSACTION
    ENDIF
    RETURN 2

STATIC FUNCTION CheckConstraints() AS INT
    ErrorBlock({|err| FailWorker(err)})
    VAR catalog := Path.Combine(SetDefault(), "checks.dbc")
    IF !Dbc.Create(catalog) .OR. !Dbc.Open(catalog, FALSE, FALSE, FALSE)
        THROW IOException{"Cannot open constraint fixture"}
    ENDIF
    Dbc.Select("checks")
    CREATE TABLE limits (id I PRIMARY KEY, qty I DEFAULT 5 CHECK qty >= 0)
    INSERT INTO limits (id) VALUES (1)
    TRY
        UPDATE limits SET qty = -1 WHERE id = 1
        THROW InvalidOperationException{"CHECK accepted a negative value"}
    CATCH AS Error
        NOP
    END TRY
    TRY
        INSERT INTO limits (id) VALUES (1)
        THROW InvalidOperationException{"Duplicate accepted"}
    CATCH AS Error
        NOP
    END TRY
    INSERT INTO limits (id) VALUES (2)
    DbGoTop()
    IF RecCount() != 2 .OR. (INT)FieldGet(2) != 5 .OR. !Seek(2, "limits", "id")
        THROW InvalidOperationException{"Constraint retry failed"}
    ENDIF
    CLOSE DATABASES ALL
    RETURN 0
