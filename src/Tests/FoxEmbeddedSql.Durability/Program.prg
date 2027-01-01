USING System
USING System.IO
USING System.Reflection
USING System.Threading
USING System.Collections.Generic
USING XSharp.RDD

#include "FoxProSql.xh"

// One process per phase. The controller owns the only means of resuming a
// stopped writer: it kills the process or powers off the disposable guest.
FUNCTION Start(args AS STRING[]) AS INT STRICT
    RETURN RunPhase(List<STRING>{args})

STATIC FUNCTION RunPhase(options AS List<STRING>) AS INT
    TRY
        VAR role := options[0]
        VAR seed := Int32.Parse(options[1])
        VAR point := options[2]
        VAR occurrence := Int32.Parse(options[3])
        SetDefault(Environment.CurrentDirectory)
        RddSetDefault("DBFVFP")
        RuntimeState.SetValue(Set.AutoOpen, TRUE)
        RuntimeState.SetValue(Set.FoxLock, TRUE)
        SET DELETED OFF
        DO CASE
        CASE role == "init"
            CREATE TABLE first_rows FREE (id I, note M)
            INDEX ON id TAG byid CANDIDATE
            INDEX ON -id TAG reverseid
            INSERT INTO first_rows VALUES (1, "initial")
            FieldPut(2, MemoValue(seed, 1))
            CLOSE TABLES
            VAR home := Environment.CurrentDirectory
            SetDefault(Path.Combine(home, "peer"))
            CREATE TABLE second_rows FREE (id I)
            INSERT INTO second_rows VALUES (1)
            CLOSE TABLES
            SetDefault(home)
            CheckRows(seed, FALSE)
        CASE role == "write"
            DbTransactionManager.TransactionDurability := TRUE
            OpenPair(TRUE)
            BEGIN TRANSACTION
                UPDATE first_rows SET id = 2 WHERE id = 1
                DbSelectArea("first_rows")
                DbGoTop()
                FieldPut(2, MemoValue(seed, 2))
                UPDATE second_rows SET id = 2 WHERE id = 1
                BEGIN TRANSACTION
                    INSERT INTO first_rows VALUES (4, "rolled back")
                ROLLBACK
                BEGIN TRANSACTION
                    INSERT INTO first_rows VALUES (3, "appended")
                    INSERT INTO second_rows VALUES (3)
                    DELETE FROM second_rows WHERE id = 3
                END TRANSACTION
            Arm(point, occurrence)
            END TRANSACTION
            CLOSE TABLES
            IF point == "random"
                StopHere("finished")
            ENDIF
        CASE role == "restore"
            Arm(point, occurrence)
            DbTransactionManager.RecoverTable(Path.GetFullPath("first_rows.dbf"))
        CASE role == "blocked"
            TRY
                DbTransactionManager.RecoverTable(Path.GetFullPath("first_rows.dbf"))
            CATCH failure AS InvalidDataException
                Console.WriteLine(failure:Message)
                RETURN 0
            CATCH failure AS IOException
                IF point != "io"
                    THROW
                ENDIF
                Console.WriteLine(failure:Message)
                RETURN 0
            END TRY
            THROW InvalidDataException{"Unsafe recovery was accepted"}
        CASE role == "explicit" .OR. role == "auto"
            VAR owner := Path.GetFullPath("first_rows.dbf")
            IF role == "explicit"
                DbTransactionManager.RecoverTable(owner)
            ENDIF
            CheckRows(seed, point == "new")
            DbTransactionManager.RecoverTable(owner)
            CheckRows(seed, point == "new")
            FOREACH VAR folder IN <STRING>{Environment.CurrentDirectory, Path.GetFullPath("peer")}
                RequireClean(DbTransactionManager.InspectJournalArtifacts(folder):Count == 0, "Residual artifacts in " + folder)
            NEXT
        CASE role == "reuse"
            DbTransactionManager.TransactionDurability := TRUE
            OpenPair(TRUE)
            BEGIN TRANSACTION
                INSERT INTO second_rows VALUES (7)
            ROLLBACK
            BEGIN TRANSACTION
                UPDATE second_rows SET id = 8 WHERE id < 3
            END TRANSACTION
            CLOSE TABLES
            OpenPair(TRUE)
            DbSelectArea("second_rows")
            DbGoTop()
            RequireClean((INT)FieldGet(1) == 8 .AND. RecCount() == IIF(point == "new", 2, 1), "Database reuse failed")
            BEGIN TRANSACTION
                IF point == "new"
                    UPDATE second_rows SET id = 2 WHERE id = 8
                ELSE
                    UPDATE second_rows SET id = 1 WHERE id = 8
                ENDIF
            END TRANSACTION
            CLOSE TABLES
            CheckRows(seed, point == "new")
        OTHERWISE
            THROW ArgumentException{role}
        ENDCASE
        RETURN 0
    CATCH failure AS Exception
        Console.Error.WriteLine(failure)
        RETURN 1
    END TRY

STATIC FUNCTION StopHere(step AS STRING) AS VOID
    Console.WriteLine("READY " + step)
    Console.Out:Flush()
    IF step != "random"
        Thread.Sleep(180000)
        THROW TimeoutException{"Controller did not interrupt " + step}
    ENDIF
    RETURN

STATIC FUNCTION Arm(point AS STRING, occurrence AS INT) AS VOID
    IF point == "random"
        StopHere(point)
        RETURN
    ENDIF
    VAR flags := BindingFlags.NonPublic | BindingFlags.Static
    VAR probe := (Action<STRING>){step =>
        IF step == point
            occurrence--
            IF occurrence == 0
                StopHere(step)
            ENDIF
        ENDIF
    }
    VAR storage := (Action<STRING, STRING>){step, file => probe:Invoke(step)}
    TYPEOF(DbTransactionManager):Assembly:GetType("XSharp.RDD.DurableUndo", TRUE):GetMethod("SetProbe", flags):Invoke(NULL, <OBJECT>{probe})
    TYPEOF(DBFVFP):Assembly:GetType("XSharp.RDD.DbCommitJournal", TRUE):GetMethod("SetStorageFault", flags):Invoke(NULL, <OBJECT>{storage})
    RETURN

STATIC FUNCTION OpenPair(enroll AS LOGIC) AS VOID
    FOREACH VAR name IN <STRING>{"first_rows", "second_rows"}
        VAR folder := IIF(name == "first_rows", Environment.CurrentDirectory, Path.GetFullPath("peer"))
        RequireClean(DbUseArea(TRUE, "DBFVFP", Path.Combine(folder, name + ".dbf"), name, TRUE, FALSE), "Open " + name)
        IF enroll
            RequireClean(MakeTransactable(), "Enroll " + name)
        ENDIF
    NEXT
    RETURN

STATIC FUNCTION MemoValue(seed AS INT, key AS INT) AS STRING
    RETURN seed:ToString() + String{(CHAR)(64 + key), 4096 + seed % 512 + key}

STATIC FUNCTION RequireClean(ok AS LOGIC, message AS STRING) AS VOID
    IF !ok
        THROW InvalidDataException{message}
    ENDIF
    RETURN

STATIC FUNCTION CheckRows(seed AS INT, committed AS LOGIC) AS VOID
    OpenPair(FALSE)
    VAR expected := IIF(committed, 2, 1)
    FOREACH VAR name IN <STRING>{"first_rows", "second_rows"}
        DbSelectArea(name)
        RequireClean(RecCount() == expected, name + " record count")
        FOR VAR row := 1 TO expected
            DbGoTo(row)
            VAR key := IIF(row == 1, expected, 3)
            RequireClean((INT)FieldGet(1) == key, name + " key")
            RequireClean(Deleted() == (row == 2 .AND. name == "second_rows"), name + " deletion")
            IF name == "first_rows"
                RequireClean(String.Equals((STRING)FieldGet(2), IIF(row == 1, MemoValue(seed, key), "appended"), StringComparison.Ordinal), "Memo mismatch")
            ENDIF
        NEXT
    NEXT
    DbSelectArea("first_rows")
    FOREACH VAR tag IN <STRING>{"byid", "reverseid"}
        VAR sign := IIF(tag == "byid", 1, -1)
        OrdSetFocus(tag)
        DbGoTop()
        FOR VAR pos := 1 TO expected
            VAR row := IIF(sign == 1, pos, expected + 1 - pos)
            RequireClean(!Eof() .AND. RecNo() == row, tag + " traversal")
            DbSkip()
        NEXT
        RequireClean(Eof(), tag + " extra key")
        FOR VAR key := 1 TO 4
            VAR present := key == expected .OR. (key == 3 .AND. committed)
            RequireClean(Seek(sign * key, "first_rows", tag) == present, tag + " seek " + key:ToString())
            IF present
                RequireClean((INT)FieldGet(1) == key, tag + " record reference")
            ENDIF
        NEXT
    NEXT
    CLOSE TABLES
    RETURN
