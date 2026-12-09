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
        PUBLIC METHOD NestedRollbackMarksOuterScopeRollbackOnly() AS VOID
            RunInEmbeddedSqlScope({ => TestDbcWriteTransactionNestedRollback() }, FALSE)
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
        Xunit.Assert.Equal(1, (INT)FieldGet(1))
        Xunit.Assert.Equal("before", AllTrim((STRING)FieldGet(2)))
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

FUNCTION CreateDbcTransactionTestTable(databasePath AS STRING) AS STRING
    Xunit.Assert.True(XSharp.RDD.Dbc.Create(databasePath))
    Xunit.Assert.True(XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE))
    XSharp.RDD.Dbc.Select(System.IO.Path.GetFileNameWithoutExtension(databasePath))
    CREATE TABLE txn_rows (id I, label C(20), notes M)
    INDEX ON id TAG txn_id
    INSERT INTO txn_rows VALUES (1, "before", "original memo")
    DbCommit()
    LOCAL tablePath := (STRING)DbInfo(DBI_FULLPATH) AS STRING
    USE IN txn_rows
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
