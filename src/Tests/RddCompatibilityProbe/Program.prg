USING System
USING System.IO

#include "FoxProSql.xh"

FUNCTION Start() AS VOID STRICT
    TRY
        RunProbe()
        Environment.Exit(0)
    CATCH ex AS Exception
        Console.Error.WriteLine(ex:ToString())
        VAR lastRddError := XSharp.RuntimeState.LastRddError
        IF lastRddError != NULL
            Console.Error.WriteLine("Last RDD error: " + lastRddError:ToString())
        ENDIF
        Environment.Exit(1)
    END TRY
RETURN

FUNCTION RunProbe() AS VOID STRICT
    VAR args := Environment.GetCommandLineArgs()
    IF args:Length < 4
        THROW Exception{"Usage: CompatibilityProbe <CREATE|VERIFY|VERIFYAPPEND|VERIFY3> <driver> <dbf path>"}
    ENDIF
    VAR operation := args[2]:ToUpperInvariant()
    VAR driver := args[3]:ToUpperInvariant()
    VAR path := Path.GetFullPath(args[4])
    VAR databasePath := ""
    IF args:Length >= 5 .AND. Path.GetExtension(args[5]):Equals(".dbc", StringComparison.OrdinalIgnoreCase)
        databasePath := Path.GetFullPath(args[5])
        IF !XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE)
            THROW Exception{"Could not open database container " + databasePath}
        ENDIF
        XSharp.RDD.Dbc.Select(Path.GetFileNameWithoutExtension(databasePath))
    ENDIF
    VAR indexPath := ""
    IF driver == "DBFCDX" .OR. driver == "DBFVFP"
        indexPath := Path.ChangeExtension(path, ".cdx")
    ELSEIF driver == "DBFNTX"
        indexPath := Path.ChangeExtension(path, ".ntx")
    ENDIF
    VAR alias := "compat_probe"
    IF operation == "TAILVERIFY"
        IF !DbUseArea(TRUE, driver, path, alias, TRUE, FALSE)
            THROW Exception{"Could not open trailing-character table " + path}
        ENDIF
        DbGoto(1)
        VAR value := (STRING)FieldGet(2)
        Console.WriteLine("TAIL_LENGTH=" + value:Length:ToString())
        Console.WriteLine("TAIL_TAB_INDEX=" + value:IndexOf(Chr(9)):ToString())
        Console.WriteLine("TAIL_LAST_CODE=" + IIF(value:Length == 0, "0", ((INT)value[value:Length - 1]):ToString()))
        DbCloseArea()
        RETURN
    ENDIF
    IF operation == "TYPEKEYVERIFY"
        Console.WriteLine("TYPEKEY_OPENING")
        IF !DbUseArea(TRUE, driver, path, alias, TRUE, FALSE) .OR. !DbSetIndex(indexPath)
            THROW Exception{"Could not open Currency/DateTime tags " + path}
        ENDIF
        Console.WriteLine("TYPEKEY_OPEN")
        DbSetOrder(1)
        Console.WriteLine("TYPEKEY_ORDERED")
        DbGoto(1)
        Console.WriteLine("TYPEKEY_GOTO")
        VAR currencyKey := FieldGet(2)
        Console.WriteLine("TYPEKEY_VALUE_READ=" + Convert.ToString((OBJECT)currencyKey))
        VAR currencyFound := DbSeek(currencyKey)
        Console.WriteLine("TYPEKEY_CURRENCY_DONE")
        Console.WriteLine("CURRENCY_SEEK=" + currencyFound:ToString())
        IF currencyFound
            Console.WriteLine("CURRENCY_ROW=" + Convert.ToString((OBJECT)FieldGet(1)))
        ENDIF
        DbSetOrder(2)
        Console.WriteLine("TYPEKEY_DATETIME_SEEKING")
        DbGoto(2)
        VAR dateTimeKey := FieldGet(3)
        VAR dateTimeFound := DbSeek(dateTimeKey)
        Console.WriteLine("DATETIME_SEEK=" + dateTimeFound:ToString())
        IF dateTimeFound
            Console.WriteLine("DATETIME_ROW=" + Convert.ToString((OBJECT)FieldGet(1)))
        ENDIF
        DbCloseArea()
        RETURN
    ENDIF
    IF operation == "NULLSEEK"
        IF !DbUseArea(TRUE, driver, path, alias, TRUE, FALSE) .OR. !DbSetIndex(indexPath)
            THROW Exception{"Could not open nullable-key tag " + path}
        ENDIF
        DbSetOrder(1)
        VAR nullFound := DbSeek(NULL)
        Console.WriteLine("NULL_SEEK=" + nullFound:ToString())
        IF nullFound
            Console.WriteLine("NULL_ROW=" + Convert.ToString((OBJECT)FieldGet(2)))
        ENDIF
        Console.WriteLine("VALUE_SEEK=" + DbSeek(1):ToString())
        DbCloseArea()
        RETURN
    ENDIF
    IF operation == "FREECANDIDATEDUP"
        IF !DbUseArea(TRUE, driver, path, alias, TRUE, FALSE) .OR. !DbSetIndex(indexPath)
            THROW Exception{"Could not open free candidate table " + path}
        ENDIF
        DbAppend()
        FieldPut(1, 1)
        FieldPut(2, "duplicate")
        RuntimeState.LastRddError := NULL
        VAR commitSucceeded := FALSE
        TRY
            commitSucceeded := DbCommit()
        CATCH
            NOP
        END TRY
        VAR rejected := !commitSucceeded .OR. RuntimeState.LastRddError != NULL .OR. RecCount() == 2
        Console.WriteLine(IIF(rejected, "FREE_CANDIDATE_DUPLICATE_REJECTED", "FREE_CANDIDATE_DUPLICATE_ACCEPTED"))
        DbCloseArea()
        RETURN
    ENDIF
    IF operation == "RIORPHAN"
        IF !DbUseArea(TRUE, driver, path, alias, TRUE, FALSE)
            THROW Exception{"Could not open RI child table " + path}
        ENDIF
        RuntimeState.LastRddError := NULL
        VAR rejected := FALSE
        TRY
            DbAppend()
            FieldPut(1, 999)
            FieldPut(2, "orphan")
            DbCommit()
            rejected := RuntimeState.LastRddError != NULL
        CATCH
            rejected := TRUE
        END TRY
        Console.WriteLine(IIF(rejected, "RI_ORPHAN_REJECTED", "RI_ORPHAN_ACCEPTED"))
        Console.WriteLine("RI_CHILD_COUNT=" + RecCount():ToString())
        DbCloseArea()
        IF databasePath != ""
            XSharp.RDD.Dbc.Close(TRUE)
        ENDIF
        RETURN
    ENDIF
    IF operation == "DROP_PARENT"
        VAR dropped := FALSE
        TRY
            dropped := __VFPRemoveTable("ri_parent", TRUE, FALSE)
        CATCH ex AS Exception
            Console.WriteLine("DROP_PARENT_ERROR=" + ex:Message)
        END TRY
        Console.WriteLine(IIF(dropped, "DROP_PARENT_ALLOWED", "DROP_PARENT_REJECTED"))
        IF databasePath != ""
            XSharp.RDD.Dbc.Close(TRUE)
        ENDIF
        RETURN
    ENDIF
    IF operation == "DBC_REWRITE"
        VAR table := XSharp.RDD.DbcManager.ActiveDatabase:FindTable("LongKeyTable")
        IF table == NULL .OR. table:Fields:Count < 2
            THROW Exception{"Could not find feature table fields for DBC rewrite"}
        ENDIF
        table:Fields[1]:Properties:Add(XSharp.RDD.DatabasePropertyType.Caption, "rewritten by older runtime")
        XSharp.RDD.Dbc.Close(TRUE)
        Console.WriteLine("DBC_PROPERTY_REWRITTEN")
        RETURN
    ENDIF
    IF operation == "DBC_VERIFY"
        VAR table := XSharp.RDD.DbcManager.ActiveDatabase:FindTable("LongKeyTable")
        IF table == NULL .OR. table:Fields:Count < 3
            THROW Exception{"Could not find feature table after DBC rewrite"}
        ENDIF
        VAR field := table:Fields[1]
        VAR defaultValue := field:Properties:GetValue<STRING>(XSharp.RDD.DatabasePropertyType.DefaultValue)
        VAR ruleValue := field:Properties:GetValue<STRING>(XSharp.RDD.DatabasePropertyType.RuleExpression)
        VAR caption := field:Properties:GetValue<STRING>(XSharp.RDD.DatabasePropertyType.Caption)
        Console.WriteLine("DBC_DEFAULT=" + Convert.ToString(defaultValue))
        Console.WriteLine("DBC_RULE_PRESENT=" + (!String.IsNullOrEmpty(ruleValue)):ToString())
        Console.WriteLine("DBC_CAPTION=" + Convert.ToString(caption))
        IF defaultValue != "new" .OR. String.IsNullOrEmpty(ruleValue) .OR. caption != "rewritten by older runtime"
            THROW Exception{"DBC field properties were not preserved after older-runtime rewrite"}
        ENDIF
        XSharp.RDD.Dbc.Close(TRUE)
        RETURN
    ENDIF
    IF operation == "AUTOOVERFLOW"
        IF !DbUseArea(TRUE, driver, path, alias, TRUE, FALSE)
            THROW Exception{"Could not open AUTOINC boundary table " + path}
        ENDIF
        DbAppend()
        FieldPut(4, "last")
        DbCommit()
        RuntimeState.LastRddError := NULL
        VAR secondAppendAccepted := FALSE
        TRY
            DbAppend()
            FieldPut(4, "overflow")
            DbCommit()
            secondAppendAccepted := RuntimeState.LastRddError == NULL .AND. RecCount() > 1
        CATCH ex AS Exception
            Console.WriteLine("AUTOINC_ERROR=" + ex:Message)
        END TRY
        Console.WriteLine("AUTOINC_SECOND_APPEND=" + secondAppendAccepted:ToString())
        Console.WriteLine("AUTOINC_COUNT=" + RecCount():ToString())
        Console.WriteLine("AUTOINC_RDD_ERROR=" + (RuntimeState.LastRddError != NULL):ToString())
        Console.WriteLine("AUTOINC_COUNTERS=" + Convert.ToString((OBJECT)DbFieldInfo(DBS_COUNTER, 1)) + "," + ;
            Convert.ToString((OBJECT)DbFieldInfo(DBS_COUNTER, 2)) + "," + Convert.ToString((OBJECT)DbFieldInfo(DBS_COUNTER, 3)))
        DbCloseArea()
        RETURN
    ENDIF
    IF operation == "READONLY"
        IF !DbUseArea(TRUE, driver, path, alias, TRUE, TRUE)
            THROW Exception{"Could not open read-only table " + path}
        ENDIF
        RuntimeState.LastRddError := NULL
        VAR writeSucceeded := FALSE
        TRY
            DbAppend()
            FieldPut(1, 99)
            FieldPut(2, "readonly")
            DbCommit()
            writeSucceeded := RuntimeState.LastRddError == NULL .AND. RecCount() > 2
        CATCH ex AS Exception
            Console.WriteLine("READONLY_ERROR=" + ex:Message)
        END TRY
        Console.WriteLine("READONLY_WRITE=" + writeSucceeded:ToString())
        Console.WriteLine("READONLY_COUNT=" + RecCount():ToString())
        Console.WriteLine("READONLY_RDD_ERROR=" + (RuntimeState.LastRddError != NULL):ToString())
        DbCloseArea()
        RETURN
    ENDIF
    IF operation == "LOCKAPPEND"
        IF args:Length < 6 .OR. !DbUseArea(TRUE, driver, path, alias, TRUE, FALSE) .OR. !DbSetIndex(indexPath)
            THROW Exception{"Usage: LOCKAPPEND DBFCDX <path> <worker> <count>"}
        ENDIF
        VAR worker := Int32.Parse(args[5])
        VAR appendCount := Int32.Parse(args[6])
        FOR VAR index := 1 TO appendCount
            RuntimeState.LastRddError := NULL
            DbAppend()
            FieldPut(1, worker * 100000 + index)
            FieldPut(2, "worker" + worker:ToString())
            DbCommit()
            IF RuntimeState.LastRddError != NULL
                THROW Exception{"Concurrent append recorded an RDD error: " + RuntimeState.LastRddError:Message}
            ENDIF
        NEXT
        DbCloseArea()
        Console.WriteLine("LOCK_APPEND_OK=" + worker:ToString() + "," + appendCount:ToString())
        RETURN
    ENDIF
    IF operation == "LOCKVERIFY"
        IF args:Length < 5 .OR. !DbUseArea(TRUE, driver, path, alias, TRUE, FALSE) .OR. !DbSetIndex(indexPath)
            THROW Exception{"Usage: LOCKVERIFY DBFCDX <path> <count>"}
        ENDIF
        VAR appendCount := Int32.Parse(args[5])
        IF RecCount() != 2 + appendCount * 2
            THROW Exception{"Mixed-runtime concurrent append count mismatch: " + RecCount():ToString()}
        ENDIF
        VAR verifiedCount := RecCount()
        FOR VAR worker := 1 TO 2
            FOR VAR index := 1 TO appendCount
                IF !DbSeek(worker * 100000 + index)
                    THROW Exception{"Mixed-runtime concurrent key missing"}
                ENDIF
            NEXT
        NEXT
        DbCloseArea()
        Console.WriteLine("LOCK_VERIFY_OK=" + verifiedCount:ToString())
        RETURN
    ENDIF
    IF operation == "RIMETAVERIFY"
        VAR riTable := XSharp.RDD.DbcManager.ActiveDatabase:FindTable("ri_child")
        IF riTable == NULL .OR. riTable:Relations:Count != 1 .OR. riTable:Relations[0]:RIInfo != "IIR"
            THROW Exception{"RI metadata mismatch in " + databasePath}
        ENDIF
        Console.WriteLine("RIINFO=" + riTable:Relations[0]:RIInfo)
        RETURN
    ENDIF
    IF operation == "VERIFYRICHILD"
        IF !DbUseArea(TRUE, driver, path, alias, TRUE, FALSE) .OR. RecCount() != 1
            THROW Exception{"Could not open RI child table " + path}
        ENDIF
        DbGoto(1)
        IF FieldGet(1) != 1 .OR. FieldGet(2) != "child"
            THROW Exception{"RI child table data mismatch for " + path}
        ENDIF
        DbCloseArea()
        RETURN
    ENDIF
    IF operation == "CANDIDATEVERIFY" .OR. operation == "CANDIDATEAPPEND" .OR. operation == "CANDIDATEVERIFY3" .OR. operation == "CANDIDATEDUPLICATE"
        IF !DbUseArea(TRUE, driver, path, alias, TRUE, FALSE) .OR. !DbSetIndex(indexPath)
            THROW Exception{"Could not open candidate table " + path}
        ENDIF
        DbSetOrder(1)
        VAR candidateCount := IIF(operation == "CANDIDATEVERIFY3", 3, 2)
        IF RecCount() != candidateCount
            THROW Exception{"Candidate table record count mismatch for " + path}
        ENDIF
        DbGoto(1)
        IF FieldGet(1) != 1 .OR. FieldGet(2) != "one"
            THROW Exception{"Candidate table first row mismatch for " + path}
        ENDIF
        DbGoto(2)
        IF FieldGet(1) != 2 .OR. FieldGet(2) != "two"
            THROW Exception{"Candidate table second row mismatch for " + path}
        ENDIF
        IF operation == "CANDIDATEAPPEND"
            DbAppend()
            FieldPut(1, 3)
            FieldPut(2, "legacy")
        ELSEIF operation == "CANDIDATEDUPLICATE"
            DbAppend()
            Console.WriteLine("CANDIDATE_DUPLICATE_APPENDED")
            FieldPut(1, 3)
            Console.WriteLine("CANDIDATE_DUPLICATE_FIELD1_SET")
            FieldPut(2, "one")
            Console.WriteLine("CANDIDATE_DUPLICATE_FIELD2_SET")
            Console.WriteLine("CANDIDATE_DUPLICATE_COMMITTING")
            VAR duplicateCommit := DbCommit()
            Console.WriteLine("CANDIDATE_DUPLICATE_COMMITTED")
            VAR duplicateAccepted := duplicateCommit .AND. XSharp.RuntimeState.LastRddError == NULL
            IF duplicateAccepted
                DbGoto(3)
                duplicateAccepted := FieldGet(1) == 3 .AND. FieldGet(2) == "one"
            ENDIF
            DbCloseArea()
            Console.WriteLine(IIF(duplicateAccepted, "CANDIDATE_DUPLICATE_ACCEPTED", "CANDIDATE_DUPLICATE_REJECTED"))
            RETURN
        ELSEIF operation == "CANDIDATEVERIFY3"
            DbGoto(3)
            IF FieldGet(1) != 3 .OR. FieldGet(2) != "legacy"
                THROW Exception{"Candidate appended row mismatch for " + path}
            ENDIF
        ENDIF
        IF operation == "CANDIDATEVERIFY" .OR. operation == "CANDIDATEVERIFY3"
            IF !DbSeek(2) .OR. FieldGet(1) != 2 .OR. FieldGet(2) != "two"
                THROW Exception{"Candidate index lookup mismatch for " + path}
            ENDIF
        ENDIF
        DbCloseArea()
        RETURN
    ENDIF
    IF operation == "LONGVERIFY" .OR. operation == "LONGAPPEND" .OR. operation == "LONGVERIFY3" .OR. operation == "LONGKEYVERIFY" .OR. operation == "LONGKEYAPPEND" .OR. operation == "LONGKEYVERIFY3"
        VAR isLongKey := operation:StartsWith("LONGKEY")
        Console.WriteLine("LONG_OPENING")
        IF !DbUseArea(TRUE, driver, path, alias, TRUE, FALSE)
            THROW Exception{"Could not open long-name table " + path}
        ENDIF
        Console.WriteLine("LONG_OPENED")
        IF isLongKey
            IF !DbSetIndex(indexPath)
                THROW Exception{"Could not open long-name index " + indexPath}
            ENDIF
            Console.WriteLine("LONG_INDEX_OPENED")
            DbSetOrder(1)
            Console.WriteLine("LONG_ORDER_SET")
        ENDIF
        VAR longCount := IIF(operation:EndsWith("VERIFY3"), 3, 2)
        IF RecCount() != longCount
            THROW Exception{"Long-name table record count mismatch for " + path}
        ENDIF
        DbGoto(1)
        Console.WriteLine("LONG_ROW1_READ")
        IF FieldGet(1) != 1 .OR. FieldGet(2) != "one"
            THROW Exception{"Long-name table first row mismatch for " + path}
        ENDIF
        DbGoto(2)
        Console.WriteLine("LONG_ROW2_READ")
        IF FieldGet(1) != 2 .OR. FieldGet(2) != "two"
            THROW Exception{"Long-name table second row mismatch for " + path}
        ENDIF
        IF operation == "LONGAPPEND" .OR. operation == "LONGKEYAPPEND"
            DbAppend()
            FieldPut(1, 3)
            FieldPut(2, "legacy")
        ELSEIF operation == "LONGVERIFY3" .OR. operation == "LONGKEYVERIFY3"
            DbGoto(3)
            IF FieldGet(1) != 3 .OR. FieldGet(2) != "legacy"
                THROW Exception{"Long-name appended row mismatch for " + path}
            ENDIF
        ENDIF
        IF isLongKey .AND. (operation == "LONGKEYVERIFY" .OR. operation == "LONGKEYVERIFY3")
            Console.WriteLine("LONG_SEEK_START")
            IF !DbSeek(IIF(operation == "LONGKEYVERIFY3", "legacy", "two")) .OR. FieldGet(2) != IIF(operation == "LONGKEYVERIFY3", "legacy", "two")
                THROW Exception{"Long-name tag lookup mismatch for " + path}
            ENDIF
            Console.WriteLine("LONG_SEEK_DONE")
        ENDIF
        DbCloseArea()
        RETURN
    ENDIF
    IF operation == "AUTOVERIFY" .OR. operation == "AUTOAPPEND" .OR. operation == "AUTOVERIFY3"
        IF !DbUseArea(TRUE, driver, path, alias, TRUE, FALSE)
            THROW Exception{"Could not open AUTOINC table " + path}
        ENDIF
        VAR autoCount := IIF(operation == "AUTOVERIFY3", 3, 2)
        IF RecCount() != autoCount
            THROW Exception{"AUTOINC table record count mismatch for " + path}
        ENDIF
        DbGoto(1)
        IF FieldGet(1) != 10 .OR. FieldGet(2) != "one"
            THROW Exception{"AUTOINC table first row mismatch for " + path}
        ENDIF
        DbGoto(2)
        IF FieldGet(1) != 13 .OR. FieldGet(2) != "two"
            THROW Exception{"AUTOINC table second row mismatch for " + path}
        ENDIF
        IF operation == "AUTOAPPEND"
            DbAppend()
            FieldPut(2, "legacy")
        ELSEIF operation == "AUTOVERIFY3"
            DbGoto(3)
            IF FieldGet(1) != 16 .OR. FieldGet(2) != "legacy"
                THROW Exception{"AUTOINC appended row mismatch for " + path}
            ENDIF
        ENDIF
        DbCloseArea()
        RETURN
    ENDIF
    IF operation == "RULEVERIFY" .OR. operation == "RULEAPPEND" .OR. operation == "RULEVERIFY3" .OR. operation == "RULEBADAPPEND" .OR. operation == "RULEDUMP3"
        IF !DbUseArea(TRUE, driver, path, alias, TRUE, FALSE)
            THROW Exception{"Could not open CHECK/DEFAULT table " + path}
        ENDIF
        VAR ruleCount := IIF(operation == "RULEVERIFY3" .OR. operation == "RULEDUMP3", 3, 2)
        IF RecCount() != ruleCount
            THROW Exception{"CHECK/DEFAULT table record count mismatch for " + path}
        ENDIF
        DbGoto(1)
        IF FieldGet(1) != 1 .OR. FieldGet(2) != 5 .OR. FieldGet(3) != "new"
            THROW Exception{"CHECK/DEFAULT table first row mismatch for " + path}
        ENDIF
        DbGoto(2)
        IF FieldGet(1) != 2 .OR. FieldGet(2) != 5 .OR. FieldGet(3) != "new"
            THROW Exception{"CHECK/DEFAULT table second row mismatch for " + path}
        ENDIF
        IF operation == "RULEDUMP3"
            DbGoto(3)
            Console.WriteLine("RULE_ROW3=" + Convert.ToString((OBJECT)FieldGet(1)) + "," + ;
                Convert.ToString((OBJECT)FieldGet(2)) + "," + Convert.ToString((OBJECT)FieldGet(3)))
            DbCloseArea()
            RETURN
        ENDIF
        IF operation == "RULEAPPEND"
            DbAppend()
        ELSEIF operation == "RULEBADAPPEND"
            DbAppend()
            Console.WriteLine("RULE_BAD_APPEND_DONE")
            FieldPut(1, 3)
            Console.WriteLine("RULE_BAD_FIELD1_SET")
            FieldPut(2, -1)
            Console.WriteLine("RULE_BAD_FIELD2_SET")
            Console.WriteLine("RULE_BAD_COMMITTING")
            DbCommit()
            Console.WriteLine("RULE_BAD_COMMITTED")
            DbCloseArea()
            Console.WriteLine("RULE_CHECK_VIOLATION_ACCEPTED")
            RETURN
        ELSEIF operation == "RULEVERIFY3"
            DbGoto(3)
            IF FieldGet(1) != 0 .OR. FieldGet(2) != 5 .OR. FieldGet(3) != "new"
                THROW Exception{"CHECK/DEFAULT appended row mismatch for " + path}
            ENDIF
        ENDIF
        DbCloseArea()
        RETURN
    ENDIF
    IF operation == "FEATUREVERIFY" .OR. operation == "FEATUREAPPEND" .OR. operation == "FEATUREVERIFY3" .OR. operation == "FEATUREBADAPPEND" .OR. operation == "FEATUREDUPLICATE"
        IF !DbUseArea(TRUE, driver, path, alias, TRUE, FALSE)
            THROW Exception{"DbUseArea failed for feature table " + path}
        ENDIF
        IF !DbSetIndex(indexPath)
            THROW Exception{"DbSetIndex failed for feature table " + path}
        ENDIF
        DbSetOrder(1)
        VAR featureTable := XSharp.RDD.DbcManager.ActiveDatabase:FindTable("LongKeyTable")
        Console.WriteLine("TABLE_NAME=" + featureTable:ObjectName)
        Console.WriteLine("FIELD_NAME=" + FieldName(2))
        Console.WriteLine("DBC_FIELD_NAME=" + featureTable:Fields[1]:ObjectName)
        VAR featureCount := IIF(operation == "FEATUREVERIFY3", 3, 2)
        IF RecCount() != featureCount
            THROW Exception{"Unexpected feature table record count for " + path}
        ENDIF
        DbGoto(1)
        IF FieldGet(1) != 10 .OR. FieldGet(2) != "one" .OR. FieldGet(3) != 5
            THROW Exception{"Feature table first row mismatch for " + path}
        ENDIF
        DbGoto(2)
        IF FieldGet(1) != 13 .OR. FieldGet(2) != "two" .OR. FieldGet(3) != 5
            THROW Exception{"Feature table second row mismatch for " + path}
        ENDIF
        IF operation == "FEATUREAPPEND"
            DbAppend()
            FieldPut(2, "legacy")
            DbCloseArea()
            IF databasePath != ""
                XSharp.RDD.Dbc.Close(TRUE)
            ENDIF
            RETURN
        ENDIF
        IF operation == "FEATUREBADAPPEND"
            DbAppend()
            FieldPut(2, "bad")
            FieldPut(3, -1)
            DbCommit()
            DbCloseArea()
            Console.WriteLine("CHECK_VIOLATION_ACCEPTED")
            RETURN
        ENDIF
        IF operation == "FEATUREDUPLICATE"
            DbAppend()
            FieldPut(2, "one")
            FieldPut(3, 5)
            DbCommit()
            DbCloseArea()
            Console.WriteLine("CANDIDATE_DUPLICATE_ACCEPTED")
            RETURN
        ENDIF
        IF operation == "FEATUREVERIFY3"
            DbGoto(3)
            IF FieldGet(1) != 16 .OR. FieldGet(2) != "legacy" .OR. FieldGet(3) != 5
                THROW Exception{"Feature table appended row mismatch for " + path}
            ENDIF
        ENDIF
        IF !DbSeek(13) .OR. FieldGet(1) != 13 .OR. FieldGet(2) != "two"
            THROW Exception{"Feature table candidate tag lookup mismatch for " + path}
        ENDIF
        DbCloseArea()
        IF databasePath != ""
            XSharp.RDD.Dbc.Close(TRUE)
        ENDIF
        RETURN
    ENDIF
    IF operation == "CREATE"
        IF driver == "DBF"
            IF !DbCreate(path, {{"ID", "N", 10, 0}, {"NAME", "C", 20, 0}}, driver)
                THROW Exception{"DbCreate failed for " + path}
            ENDIF
        ELSEIF !DbCreate(path, {{"ID", "N", 10, 0}, {"NAME", "C", 20, 0}, {"NOTE", "M", 4, 0}}, driver)
            THROW Exception{"DbCreate failed for " + path}
        ENDIF
        IF !DbUseArea(TRUE, driver, path, alias, TRUE, FALSE)
            THROW Exception{"DbUseArea failed after create for " + path}
        ENDIF
        DbAppend()
        FieldPut(1, 2)
        FieldPut(2, "one")
        IF driver != "DBF"
            FieldPut(3, "memo-one")
        ENDIF
        DbAppend()
        FieldPut(1, 1)
        FieldPut(2, "two")
        IF driver != "DBF"
            FieldPut(3, "memo-two")
        ENDIF
        IF driver != "DBF" .AND. !DbCreateIndex(indexPath, "ID")
            THROW Exception{"DbCreateIndex failed for " + indexPath}
        ENDIF
        DbCloseArea()
        RETURN
    ENDIF
    IF !DbUseArea(TRUE, driver, path, alias, TRUE, FALSE)
        THROW Exception{"DbUseArea failed for " + path + " using " + driver}
    ENDIF
    VAR expectedCount := IIF(operation == "VERIFY3", 3, 2)
    IF RecCount() != expectedCount
        THROW Exception{"Unexpected record count for " + path}
    ENDIF
    IF driver != "DBF"
        IF !DbSetIndex(indexPath)
            THROW Exception{"DbSetIndex failed for " + indexPath}
        ENDIF
        DbSetOrder(1)
    ENDIF
    DbGoto(1)
    IF FieldGet(1) != 2 .OR. FieldGet(2) != "one"
        THROW Exception{"Legacy record data mismatch for " + path}
    ENDIF
    IF driver != "DBF" .AND. FieldGet(3) != "memo-one"
        THROW Exception{"Memo mismatch for " + path}
    ENDIF
    IF driver != "DBF"
        IF !DbSeek(1) .OR. FieldGet(1) != 1 .OR. FieldGet(2) != "two"
            THROW Exception{"Index lookup mismatch for " + path}
        ENDIF
        IF driver != "DBF" .AND. FieldGet(3) != "memo-two"
            THROW Exception{"Indexed memo mismatch for " + path}
        ENDIF
    ENDIF
    IF operation == "VERIFYAPPEND"
        DbAppend()
        FieldPut(1, 3)
        FieldPut(2, "three")
        IF driver != "DBF"
            FieldPut(3, "memo-three")
        ENDIF
    ELSEIF operation == "VERIFY3"
        DbGoto(3)
        IF FieldGet(1) != 3 .OR. FieldGet(2) != "three"
            THROW Exception{"Appended record mismatch for " + path}
        ENDIF
        IF driver != "DBF" .AND. FieldGet(3) != "memo-three"
            THROW Exception{"Appended memo mismatch for " + path}
        ENDIF
        IF driver != "DBF" .AND. (!DbSeek(3) .OR. FieldGet(1) != 3)
            THROW Exception{"Appended index lookup mismatch for " + path}
        ENDIF
    ENDIF
    DbCloseArea()
    IF databasePath != ""
        XSharp.RDD.Dbc.Close(TRUE)
    ENDIF
    RETURN
