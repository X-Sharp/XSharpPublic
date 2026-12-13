USING System
USING System.IO
USING System.Collections.Generic
USING System.Threading
USING XSharp.RDD

#include "FoxProSql.xh"

FUNCTION Start(args AS STRING[]) AS INT STRICT
    TRY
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
    USING VAR ready := EventWaitHandle.OpenExisting(signal + role + "ready")
    USING VAR startCommit := EventWaitHandle.OpenExisting(signal + "go")
    IF role == "wait" .OR. role == "publish" .OR. role == "restore" .OR. role == "recover"
        FOREACH VAR name IN <STRING>{"first_rows", "second_rows"}
            IF !DbUseArea(TRUE, "DBFVFP", Path.Combine(directory, name + ".dbf"), name, TRUE, FALSE) .OR. !MakeTransactable()
                THROW Exception{"Cannot open " + name}
            ENDIF
        NEXT
        BEGIN TRANSACTION
            UPDATE first_rows SET id = 2, note = "replacement" WHERE id = 1
            UPDATE second_rows SET id = 2 WHERE id = 1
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
            IF op == "capture" .AND. String.Equals(Path.GetFileName(fileName), "second_rows.dbf", StringComparison.OrdinalIgnoreCase)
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
        RuntimeState.LockTries := 1
        IF !DbUseArea(TRUE, "DBFVFP", Path.Combine(directory, "shared_rows.dbf"), "shared_rows", TRUE, FALSE)
            THROW Exception{"Cannot open shared table"}
        ENDIF
        IF role == "observe"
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
