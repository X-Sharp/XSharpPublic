//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING System.Text
USING System.Threading
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING XSharp.VFP
USING Xunit

#include "FoxProSql.xh"

INTERNAL CLASS FailingIndexCapabilitiesRdd INHERIT Workarea IMPLEMENTS IDbIndexCapabilities
    PRIVATE _throwIo AS LOGIC

    CONSTRUCTOR(throwIo AS LOGIC)
        SUPER()
        SELF:_throwIo := throwIo
        RETURN

    PUBLIC PROPERTY SupportsBinaryKeyOptimization AS LOGIC GET TRUE

    PUBLIC METHOD HasCompleteOrderCoverage(orderNumber AS INT, allowNotDeletedFilter AS LOGIC, isNotDeletedFiltered OUT LOGIC) AS LOGIC
        isNotDeletedFiltered := FALSE
        IF SELF:_throwIo
            THROW IOException{"Simulated disk failure checking order coverage"}
        ENDIF
        THROW RddError{"Simulated RDD storage failure checking order coverage"}

    PUBLIC OVERRIDE PROPERTY RecCount AS DWORD GET 10u

    PUBLIC OVERRIDE METHOD OrderInfo(nOrdinal AS DWORD, info AS DbOrderInfo) AS OBJECT
        IF nOrdinal == DBOI_ORDERCOUNT
            RETURN 1
        ENDIF
        IF nOrdinal == DBOI_EXPRESSION
            RETURN "ID"
        ENDIF
        IF SELF:_throwIo
            THROW IOException{"Simulated disk failure reading order info"}
        ENDIF
        THROW RddError{"Simulated RDD storage failure reading order info"}
END CLASS

STATIC FUNCTION ReadRawBacklink(filePath AS STRING) AS STRING
    VAR rawBytes := File.ReadAllBytes(filePath)
    LOCAL pos := 32 AS INT
    // FoxPro dialect uses 1-based array indexing, so 0-based byte offset pos is rawBytes[pos + 1].
    DO WHILE pos < rawBytes:Length .AND. rawBytes[pos + 1] != 0x0D
        pos += 32
    ENDDO
    VAR backlinkOffset := pos + 1
    VAR maxLen := Math.Min(263, rawBytes:Length - backlinkOffset)
    VAR zeroPos := Array.IndexOf(rawBytes, (BYTE)0, backlinkOffset, maxLen)
    VAR backlinkLen := IIF(zeroPos >= backlinkOffset, zeroPos - backlinkOffset, maxLen)
    RETURN Encoding.ASCII:GetString(rawBytes, backlinkOffset, backlinkLen):Trim()

STATIC FUNCTION ListTempCursorFiles(tempDir AS STRING) AS HashSet<STRING>
    RETURN HashSet<STRING>{Directory.GetFiles(tempDir, "XSCUR_*.dbf"), StringComparer.OrdinalIgnoreCase}

FUNCTION ReentrantSqlUdf(nKey AS INT) AS INT
    SELECT COUNT(*) AS Cnt FROM reent_lookup WHERE LookupKey = nKey INTO CURSOR reent_inner
    VAR cnt := (INT)FieldGet(1)
    USE IN reent_inner
    RETURN cnt

FUNCTION TestDbcCatalogAndSessionIsolation() AS VOID
    VAR rootFolder := SetDefault()
    VAR db1Path := Path.Combine(rootFolder, "IsoDbOne.dbc")
    VAR db2Path := Path.Combine(rootFolder, "IsoDbTwo.dbc")

    // 1. DbcDataSession must be marked as a system session and survive worker thread exit
    //    even when multiple DataSessions exist.
    VAR workerError := (Exception)NULL
    VAR worker := Thread{{ =>
        TRY
            Xunit.Assert.True(Dbc.Create(db1Path), "Dbc.Create failed on worker: " + (RuntimeState.LastRddError?:ToString() ?? "no error"))
            Xunit.Assert.True(Dbc.Open(db1Path, FALSE, FALSE, FALSE), "Dbc.Open failed on worker: " + (RuntimeState.LastRddError?:ToString() ?? "no error"))
        CATCH ex AS Exception
            workerError := ex
        END TRY
    }}
    worker:Start()
    worker:Join()
    Xunit.Assert.Null(workerError)
    Xunit.Assert.NotNull(DbcManager.FindDatabaseByName("IsoDbOne"))

    // 2. Per-DataSession ActiveDatabase (SET DATABASE TO / DBC()) and CURSORSETPROP(..., 0)
    //    isolation while sharing the open DBC catalog list (DBUSED / ADATABASES).
    Xunit.Assert.True(Dbc.Create(db2Path))
    Xunit.Assert.True(Dbc.Open(db2Path, FALSE, FALSE, FALSE))
    Dbc.Select("IsoDbOne")
    Xunit.Assert.Equal("IsoDbOne", DbcManager.ActiveDatabase:Name, StringComparer.OrdinalIgnoreCase)
    Xunit.Assert.Equal(1, (INT)CursorGetProp("Buffering", 0))

    VAR sessionTwo := DataSession{"IsoSessionTwo"}
    VAR originalSession := RuntimeState.DataSession
    TRY
        RuntimeState.SetDataSession(sessionTwo)
        // Fresh DataSession starts with no active database and default cursor properties,
        // but still sees all open DBCs.
        Xunit.Assert.Null(DbcManager.ActiveDatabase)
        Xunit.Assert.Equal(2, DbcManager.Databases:Count)
        Xunit.Assert.Equal(1, (INT)CursorGetProp("Buffering", 0))

        Dbc.Select("IsoDbTwo")
        Xunit.Assert.True(CursorSetProp("Buffering", 3, 0))
        Xunit.Assert.Equal("IsoDbTwo", DbcManager.ActiveDatabase:Name, StringComparer.OrdinalIgnoreCase)
        Xunit.Assert.Equal(3, (INT)CursorGetProp("Buffering", 0))

        // Switch back to session 1: active DBC and buffering default must remain untouched.
        RuntimeState.SetDataSession(originalSession)
        Xunit.Assert.Equal("IsoDbOne", DbcManager.ActiveDatabase:Name, StringComparer.OrdinalIgnoreCase)
        Xunit.Assert.Equal(1, (INT)CursorGetProp("Buffering", 0))

        // Closing IsoDbTwo clears sessionTwo's ActiveDatabase reference without touching session 1.
        Xunit.Assert.True(Dbc.Close("IsoDbTwo"))
        Xunit.Assert.Equal("IsoDbOne", DbcManager.ActiveDatabase:Name, StringComparer.OrdinalIgnoreCase)
        RuntimeState.SetDataSession(sessionTwo)
        Xunit.Assert.Null(DbcManager.ActiveDatabase)
    FINALLY
        RuntimeState.SetDataSession(sessionTwo)
        sessionTwo:CloseAll()
        RuntimeState.SetDataSession(originalSession)
    END TRY

    // 3. DbcView repeated FindView() must not duplicate child Fields.
    Dbc.Select("IsoDbOne")
    CREATE TABLE view_base (Id I, Label C(12))
    INSERT INTO view_base VALUES (1, "One")
    CREATE SQL VIEW iso_view AS SELECT Id, Label FROM view_base
    VAR db1 := DbcManager.ActiveDatabase
    VAR firstLookup := db1:FindView("iso_view")
    Xunit.Assert.NotNull(firstLookup)
    Xunit.Assert.Equal(2, firstLookup:Fields:Count)
    VAR secondLookup := db1:FindView("iso_view")
    Xunit.Assert.Equal(2, secondLookup:Fields:Count)

    // 4. CursorGetProp("Database") returns catalog path on DBC table and "" on free table.
    DbSelectArea("view_base")
    VAR dbcProp := (STRING)CursorGetProp("Database")
    Xunit.Assert.False(String.IsNullOrEmpty(dbcProp))
    Xunit.Assert.Contains("IsoDbOne.dbc", dbcProp, StringComparison.OrdinalIgnoreCase)
    CREATE TABLE free_prop_tbl FREE (Id I)
    Xunit.Assert.Equal("", (STRING)CursorGetProp("Database"))
    USE IN free_prop_tbl

    // 5. DatabasePropertyCollection:GetValue(unknown) returns NULL rather than property 0.
    VAR propColl := DatabasePropertyCollection{}
    propColl:Add(DatabasePropertyType.Comment, "hello")
    Xunit.Assert.Equal("hello", (STRING)propColl:GetValue("Comment"))
    Xunit.Assert.Null(propColl:GetValue("NonExistentPropertyName"))

    // 6. Unified catalog OBJECTID generation and multi-child retirement under SET DELETED ON.
    VAR prevDeleted := SetDeleted()
    TRY
        SetDeleted(TRUE)
        CREATE TABLE churn_a (Id I PRIMARY KEY, Name C(10))
        CREATE TABLE churn_b (Id I PRIMARY KEY, Code C(10))
        USE IN churn_a
        DROP TABLE churn_a
        CREATE TABLE churn_c (Id I PRIMARY KEY, Extra C(10))
        USE IN churn_b
        USE IN churn_c
        USE IN view_base
    FINALLY
        SetDeleted(prevDeleted)
    END TRY

    // Reopen second DBC, then verify Dbc.Close(TRUE) closes all open databases cleanly.
    Xunit.Assert.True(Dbc.Open(db2Path, FALSE, FALSE, FALSE))
    Xunit.Assert.Equal(2, DbcManager.Databases:Count)
    Xunit.Assert.True(Dbc.Close(TRUE))
    Xunit.Assert.Equal(0, DbcManager.Databases:Count)
    Xunit.Assert.Null(DbcManager.ActiveDatabase)

    // Inspect raw .dbc table with SET DELETED OFF to verify unique OBJECTIDs and retired children.
    VAR savedDeleted := SetDeleted()
    TRY
        SetDeleted(FALSE)
        Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", db1Path, "raw_dbc", FALSE, TRUE))
        VAR seenIds := HashSet<INT>{}
        VAR liveChurnA := 0
        DbGoTop()
        DO WHILE !Eof()
            VAR objId := (INT)FieldGet(1)
            IF objId > 0
                Xunit.Assert.True(seenIds:Add(objId), "Duplicate OBJECTID detected in DBC: " + objId:ToString())
            ENDIF
            VAR objName := ((STRING)FieldGet(4)):Trim()
            IF !Deleted() .AND. (String.Equals(objName, "churn_a", StringComparison.OrdinalIgnoreCase) .OR. ;
                                 objName:StartsWith("churn_a.", StringComparison.OrdinalIgnoreCase))
                liveChurnA++
            ENDIF
            DbSkip(1)
        ENDDO
        Xunit.Assert.Equal(0, liveChurnA)
        USE IN raw_dbc
    FINALLY
        SetDeleted(savedDeleted)
    END TRY
    RETURN

FUNCTION TestDatabaseAdapterAndSchemaIsolation() AS VOID
    VAR rootFolder := SetDefault()
    VAR subFolder := Path.Combine(rootFolder, "subcat")
    System.IO.Directory.CreateDirectory(subFolder)
    VAR dbcPath := Path.Combine(subFolder, "NestedCat.dbc")

    Xunit.Assert.True(Dbc.Create(dbcPath))
    Xunit.Assert.True(Dbc.Open(dbcPath, FALSE, FALSE, FALSE))
    Dbc.Select("NestedCat")

    // 1. DBC table in a non-default subfolder whose OBJECTNAME differs from physical filename.
    CREATE CURSOR seed_src (Id I, Label C(10))
    INSERT INTO seed_src VALUES (1, "Alpha")
    INSERT INTO seed_src VALUES (2, "Beta")
    PRIVATE pcPhysPath := Path.Combine(subFolder, "phys_tbl.dbf")
    SELECT Id, Label FROM seed_src ORDER BY Id INTO TABLE (pcPhysPath) DATABASE NestedCat NAME LogicalCatalogTable
    USE IN LogicalCatalogTable
    USE IN seed_src

    // Unopened catalog table resolved across SELECT, INSERT, UPDATE, DELETE, and ALTER TABLE.
    SELECT Id, Label FROM LogicalCatalogTable ORDER BY Id INTO CURSOR cat_read1
    VerifyTable(2, "Unopened DBC table resolved by OBJECTNAME in SELECT", TRUE, {{1, "Alpha"}, {2, "Beta"}})

    INSERT INTO LogicalCatalogTable VALUES (3, "Gamma")
    USE IN LogicalCatalogTable
    UPDATE LogicalCatalogTable SET Label = "Beta2" WHERE Id = 2
    USE IN LogicalCatalogTable
    DELETE FROM LogicalCatalogTable WHERE Id = 1
    USE IN LogicalCatalogTable

    VAR savedDeleted := SetDeleted()
    TRY
        SetDeleted(TRUE)
        SELECT Id, Label FROM LogicalCatalogTable ORDER BY Id INTO CURSOR cat_read2
        VerifyTable(2, "DBC table resolved across INSERT/UPDATE/DELETE", TRUE, {{2, "Beta2"}, {3, "Gamma"}})
    FINALLY
        SetDeleted(savedDeleted)
    END TRY

    // 2. Path-based SELECT * FROM (fullPath) on an unopened table in another folder.
    PRIVATE pcFreeSubPath := Path.Combine(subFolder, "standalone_ro.dbf")
    CREATE TABLE (pcFreeSubPath) FREE (Id I, Tag C(8))
    INSERT INTO standalone_ro VALUES (10, "RO1")
    INSERT INTO standalone_ro VALUES (20, "RO2")
    USE IN standalone_ro

    SELECT Id, Tag FROM (pcFreeSubPath) ORDER BY Id INTO CURSOR path_sel
    VerifyTable(2, "Path-based SELECT from another folder", TRUE, {{10, "RO1"}, {20, "RO2"}})

    // 3. SELECT on a read-only .dbf file (FileAttributes.ReadOnly) must succeed cleanly.
    File.SetAttributes(pcFreeSubPath, FileAttributes.ReadOnly)
    TRY
        SELECT Id, Tag FROM (pcFreeSubPath) WHERE Id = 20 INTO CURSOR ro_sel
        VerifyTable(1, "Read-only DBF SELECT must open read-only without error", TRUE, {{20, "RO2"}})
    FINALLY
        File.SetAttributes(pcFreeSubPath, FileAttributes.Normal)
    END TRY

    // 4. SELECT ... INTO TABLE rejected with 1593 inside transaction for DBC / transactable targets,
    //    while INTO CURSOR succeeds.
    CREATE TABLE tx_free FREE (Id I)
    INSERT INTO tx_free VALUES (1)
    Xunit.Assert.True(MakeTransactable("tx_free"))
    PRIVATE pcTxFreePath := (STRING)("tx_free")->DbInfo(DBI_FULLPATH)
    CREATE CURSOR tx_src (Id I)
    INSERT INTO tx_src VALUES (99)

    BEGIN TRANSACTION
        TRY
            LOCAL caughtDbc := FALSE AS LOGIC
            TRY
                SELECT Id FROM tx_src INTO TABLE tx_out DATABASE NestedCat
            CATCH ex AS Error
                Xunit.Assert.Equal(1593u, ex:SubCode)
                caughtDbc := TRUE
            END TRY
            Xunit.Assert.True(caughtDbc, "Expected 1593 for INTO TABLE DATABASE inside transaction")

            LOCAL caughtFree := FALSE AS LOGIC
            TRY
                SELECT Id FROM tx_src INTO TABLE (pcTxFreePath)
            CATCH ex AS Error
                Xunit.Assert.Equal(1593u, ex:SubCode)
                caughtFree := TRUE
            END TRY
            Xunit.Assert.True(caughtFree, "Expected 1593 for INTO TABLE overwriting transactable free table")

            SELECT Id FROM tx_src INTO CURSOR tx_cur_ok
            VerifyTable(1, "INTO CURSOR remains allowed inside transaction", TRUE, {{99}})
        FINALLY
            ROLLBACK
        END TRY
    USE IN tx_free
    USE IN tx_src

    // 5. ALTER TABLE under RddSetDefault("DBFCDX") preserves DBFVFP driver, soft-deleted rows,
    //    relative DBC backlink (verified on disk bytes), AUTOINC values & next counter, and
    //    column Caption/DEFAULT/CHECK metadata.
    PRIVATE pcAltPath := Path.Combine(subFolder, "alt_preserve.dbf")
    CREATE TABLE (pcAltPath) (Id I AUTOINC NEXTVALUE 10 STEP 5, ;
        Qty I DEFAULT 7 CHECK Qty >= 0 ERROR "bad qty", ;
        Title C(10))
    INSERT INTO alt_preserve (Title) VALUES ("Keep1")
    INSERT INTO alt_preserve (Qty, Title) VALUES (20, "SoftDel")
    INSERT INTO alt_preserve (Qty, Title) VALUES (30, "Keep2")

    // Soft-delete row 2 while SET DELETED ON is active during ALTER TABLE.
    DbSelectArea("alt_preserve")
    VAR altEntry := DbcManager.ActiveDatabase:FindTable("alt_preserve")
    Xunit.Assert.NotNull(altEntry)
    altEntry:Fields[1]:Properties:Add(DatabasePropertyType.Caption, "Quantity Caption")
    DbGoTo(2)
    DbDelete()

    VAR prevRdd := RddSetDefault()
    savedDeleted := SetDeleted()
    TRY
        SetDeleted(TRUE)
        RddSetDefault("DBFCDX")
        ALTER TABLE alt_preserve ADD COLUMN Extra I
        Xunit.Assert.Equal("DBFVFP", RuntimeState.Workareas:CurrentWorkarea:Driver, StringComparer.OrdinalIgnoreCase)
        Xunit.Assert.Equal(3, (INT)RecCount())

        // Verify soft-deleted row 2 survived with Deleted() == TRUE and preserved AUTOINC value (15).
        SetDeleted(FALSE)
        DbGoTo(1)
        Xunit.Assert.False(Deleted())
        Xunit.Assert.Equal(10, (INT)FieldGet(1))
        Xunit.Assert.Equal(7, (INT)FieldGet(2))
        DbGoTo(2)
        Xunit.Assert.True(Deleted())
        Xunit.Assert.Equal(15, (INT)FieldGet(1))
        Xunit.Assert.Equal(20, (INT)FieldGet(2))
        DbGoTo(3)
        Xunit.Assert.False(Deleted())
        Xunit.Assert.Equal(20, (INT)FieldGet(1))

        // Next INSERT must continue AUTOINC at 25 (not restart at 10) and still apply DEFAULT 7 & CHECK!
        INSERT INTO alt_preserve (Title, Extra) VALUES ("AfterAlt", 42)
        DbGoBottom()
        Xunit.Assert.Equal(25, (INT)FieldGet(1))
        Xunit.Assert.Equal(7, (INT)FieldGet(2))
        Xunit.Assert.Equal(42, (INT)FieldGet(4))

        LOCAL checkFailed := FALSE AS LOGIC
        TRY
            INSERT INTO alt_preserve (Qty, Title, Extra) VALUES (-5, "Bad", 0)
        CATCH ex AS Error
            Xunit.Assert.Equal(1582u, ex:SubCode)
            checkFailed := TRUE
        END TRY
        Xunit.Assert.True(checkFailed, "Expected column CHECK to survive ALTER TABLE")

        // Verify raw DBF header backlink bytes are relative ("nestedcat.dbc"), NOT an absolute path.
        USE IN alt_preserve

        VAR rawBacklink := ReadRawBacklink(pcAltPath)
        Xunit.Assert.False(Path.IsPathRooted(rawBacklink), "Backlink must be relative, got: " + rawBacklink)
        Xunit.Assert.Equal("nestedcat.dbc", rawBacklink, StringComparer.OrdinalIgnoreCase)
    FINALLY
        RddSetDefault(prevRdd)
        SetDeleted(savedDeleted)
    END TRY

    // 6. Verify no leaked temp cursor files when cursor creation fails or read-only cursor closes.
    VAR tempDir := Path.GetTempPath()
    VAR beforeTemp := ListTempCursorFiles(tempDir)
    TRY
        CREATE CURSOR fail_cur (Id I PRIMARY KEY)
    CATCH AS Exception
        NOP
    END TRY
    CREATE CURSOR ro_src (Id I)
    INSERT INTO ro_src VALUES (1)
    SELECT Id FROM ro_src INTO CURSOR ro_out NOFILTER
    Xunit.Assert.True(IsReadOnly("ro_out"))
    USE IN ro_out
    USE IN ro_src
    VAR afterTemp := ListTempCursorFiles(tempDir)
    FOREACH VAR filePath IN afterTemp
        Xunit.Assert.True(beforeTemp:Contains(filePath), "Leaked temporary cursor file: " + filePath)
    NEXT
    RETURN

FUNCTION TestOptimizerCapabilitiesAndLexer() AS VOID
    VAR enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled()

    // 1. IDbIndexCapabilities O(1) coverage checks across unfiltered, FOR !DELETED(),
    //    partial FOR, UNIQUE (xBase), and CUSTOM tags.
    CREATE CURSOR cap_tbl (Id I, Flag I, Code C(6))
    INSERT INTO cap_tbl VALUES (1, 1, "abc")
    INSERT INTO cap_tbl VALUES (2, 0, "ABC")
    INSERT INTO cap_tbl VALUES (3, 1, "def")
    DbSelectArea("cap_tbl")
    DbGoTo(2)
    DbDelete()
    Xunit.Assert.True(DbCreateOrder("id_all",, "Id"))
    OrdCondSet("!DELETED()", {|| !Deleted()})
    Xunit.Assert.True(DbCreateOrder("id_nodel",, "Id"))
    OrdCondSet("Flag = 1", {|| FieldGet(2) == 1})
    Xunit.Assert.True(DbCreateOrder("id_flag",, "Id"))
    OrdCondSet()
    INDEX ON Id TAG id_cust CUSTOM
    OrdCondSet()

    VAR caps := (IDbIndexCapabilities)RuntimeState.Workareas:CurrentWorkarea
    Xunit.Assert.True(caps:SupportsBinaryKeyOptimization)
    Xunit.Assert.True(caps:HasCompleteOrderCoverage(1, FALSE, OUT VAR isNoDel1))
    Xunit.Assert.False(isNoDel1)
    Xunit.Assert.False(caps:HasCompleteOrderCoverage(2, FALSE, OUT VAR _))
    Xunit.Assert.True(caps:HasCompleteOrderCoverage(2, TRUE, OUT VAR isNoDel2))
    Xunit.Assert.True(isNoDel2)
    Xunit.Assert.False(caps:HasCompleteOrderCoverage(3, TRUE, OUT VAR _))
    Xunit.Assert.False(caps:HasCompleteOrderCoverage(4, TRUE, OUT VAR _))
    USE IN cap_tbl

    // 2. Memvar and volatile-function expression tags must be rejected by SqlIndexHelper,
    //    while pure composite tags remain eligible.
    PRIVATE mOff := 10
    PRIVATE mTagSuffix := "X"
    CREATE CURSOR mem_idx (Id I, Code C(4))
    INSERT INTO mem_idx VALUES (1, "ab  ")
    INSERT INTO mem_idx VALUES (2, "cd  ")
    DbSelectArea("mem_idx")
    Xunit.Assert.True(DbCreateOrder("mem_num",, "Id + mOff"))
    Xunit.Assert.True(DbCreateOrder("mem_cmp",, "UPPER(Code) + mTagSuffix"))
    Xunit.Assert.Null(SqlIndexHelper.FindMatchingOrder("mem_idx", "UPPER(CODE)", FALSE, 4, FALSE, FALSE, FALSE))
    VAR seeksBefore := QueryOptimizerIndexSeekCount()
    mOff := 100
    mTagSuffix := "Z"
    SELECT Id FROM mem_idx WHERE Id + mOff = 102 INTO CURSOR mem_res
    VerifyTable(1, "Mutable memvar expression tag must not return stale index results", TRUE, {{2}})
    SELECT Id FROM mem_idx WHERE UPPER(Code) = "AB  " INTO CURSOR mem_cmp_res
    VerifyTable(1, "Composite memvar tag must not trigger Rushmore seek", TRUE, {{1}})
    Xunit.Assert.Equal(seeksBefore, QueryOptimizerIndexSeekCount())
    USE IN mem_idx

    CREATE CURSOR vol_idx (Id I, Code C(4))
    INSERT INTO vol_idx VALUES (1, "ab  ")
    INSERT INTO vol_idx VALUES (2, "cd  ")
    DbSelectArea("vol_idx")
    Xunit.Assert.True(DbCreateOrder("vol_cmp",, "UPPER(Code) + STR(RECNO(), 4)"))
    Xunit.Assert.Null(SqlIndexHelper.FindMatchingOrder("vol_idx", "UPPER(CODE)", FALSE, 4, FALSE, FALSE, FALSE))
    seeksBefore := QueryOptimizerIndexSeekCount()
    SELECT Id FROM vol_idx WHERE UPPER(Code) = "CD  " INTO CURSOR vol_res1
    VerifyTable(1, "Composite tag with volatile RECNO() must not trigger Rushmore seek", TRUE, {{2}})
    Xunit.Assert.Equal(seeksBefore, QueryOptimizerIndexSeekCount())

    DbSelectArea("vol_idx")
    Xunit.Assert.True(DbCreateOrder("pure_cmp",, "UPPER(Code) + STR(Id, 4)"))
    VAR pureMatch := SqlIndexHelper.FindMatchingOrder("vol_idx", "UPPER(CODE)", FALSE, 4, FALSE, FALSE, FALSE)
    Xunit.Assert.NotNull(pureMatch)
    Xunit.Assert.Equal(SqlIndexMatchKind.CompositePrefix, pureMatch:MatchKind)
    seeksBefore := QueryOptimizerIndexSeekCount()
    SELECT Id FROM vol_idx WHERE UPPER(Code) = "CD  " INTO CURSOR vol_res2
    VerifyTable(1, "Pure composite tag should remain Rushmore-eligible", TRUE, {{2}})
    Xunit.Assert.Equal(enabled, QueryOptimizerIndexSeekCount() > seeksBefore)
    USE IN vol_idx

    // 3. Lowercase COLLATE "machine" works identically to "MACHINE".
    CREATE TABLE col_lc FREE (Code C(6) UNIQUE COLLATE "machine")
    INSERT INTO col_lc VALUES ("abc")
    INSERT INTO col_lc VALUES ("ABC")
    Xunit.Assert.Equal(2, (INT)RecCount())
    USE IN col_lc

    // 4. Filtered index join where duplicate key count exceeds filtered _innerRecordNumbers:Count.
    CREATE CURSOR fj_outer (K I)
    INSERT INTO fj_outer VALUES (1)
    CREATE CURSOR fj_inner (Id I, K I, KeepFlag I)
    FOR VAR i := 1 TO 25
        INSERT INTO fj_inner VALUES (i, 1, IIF(i >= 23, 1, 0))
    NEXT
    DbSelectArea("fj_inner")
    Xunit.Assert.True(DbCreateOrder("k_tag",, "K"))
    OrdSetFocus(0)

    SELECT i.Id FROM fj_outer o INNER JOIN fj_inner i ON o.K = i.K ;
        WHERE i.KeepFlag = 1 ORDER BY i.Id INTO CURSOR fj_res
    VerifyTable(3, "Filtered index join must traverse past non-matching duplicates", TRUE, {{23}, {24}, {25}})
    USE IN fj_inner
    USE IN fj_outer

    // 5. Optimizer propagates storage/RDD exceptions (RddError & IOException) instead of
    //    silently swallowing them into empty results or silent fallback scans.
    FOREACH VAR throwIo IN <LOGIC>{FALSE, TRUE}
        VAR failArea := RuntimeState.Workareas:FindEmptyArea(TRUE)
        VAR failRdd := FailingIndexCapabilitiesRdd{throwIo}
        failRdd:Alias := "FAIL_RDD"
        VAR savedArea := RuntimeState.CurrentWorkarea
        RuntimeState.Workareas:SetArea(failArea, failRdd)
        RuntimeState.CurrentWorkarea := failArea
        TRY
            LOCAL storageCaught := FALSE AS LOGIC
            TRY
                SqlIndexHelper.HasCompleteKeyCoverage(1, 10)
            CATCH AS IOException WHEN throwIo
                storageCaught := TRUE
            CATCH AS RddError WHEN !throwIo
                storageCaught := TRUE
            END TRY
            Xunit.Assert.True(storageCaught, "Expected storage/RDD exception to propagate from HasCompleteKeyCoverage")

            LOCAL findCaught := FALSE AS LOGIC
            TRY
                SqlIndexHelper.FindSimpleFieldOrder("FAIL_RDD", "ID", TRUE)
            CATCH AS IOException WHEN throwIo
                findCaught := TRUE
            CATCH AS RddError WHEN !throwIo
                findCaught := TRUE
            END TRY
            Xunit.Assert.True(findCaught, "Expected storage/RDD exception to propagate from FindSimpleFieldOrder")
        FINALLY
            RuntimeState.CurrentWorkarea := savedArea
            RuntimeState.Workareas:CloseArea(failArea)
        END TRY
    NEXT

    // 6. Reentrant UDF executing embedded SELECT inside an outer WHERE predicate
    //    must not corrupt outer argument/probe buffers.
    CREATE CURSOR reent_lookup (LookupKey I)
    INSERT INTO reent_lookup VALUES (10)
    INSERT INTO reent_lookup VALUES (10)
    INSERT INTO reent_lookup VALUES (30)
    CREATE CURSOR reent_outer (Id I, KeyVal I)
    INSERT INTO reent_outer VALUES (1, 10)
    INSERT INTO reent_outer VALUES (2, 20)
    INSERT INTO reent_outer VALUES (3, 30)

    SELECT Id FROM reent_outer WHERE ReentrantSqlUdf(KeyVal) >= 1 ORDER BY Id INTO CURSOR reent_res
    VerifyTable(2, "Reentrant UDF SELECT must not clobber outer predicate evaluation", TRUE, {{1}, {3}})
    USE IN reent_outer
    USE IN reent_lookup

    // 7. Lexer & SqlAliasScope fixes: N'...', signed scientific notation, EOS Length/Text,
    //    and parent-merged SqlAliasScope enumeration.
    VAR nLexer := XSqlLexer{"SELECT N'hello' AS Greeting, 1.5e-3 AS SmallNum, 2.5E+2 AS BigNum FROM t"}
    VAR tokens := nLexer:AllTokens()
    Xunit.Assert.Equal(XTokenType.STRING_CONST, tokens[1]:Type)
    Xunit.Assert.Equal("N'hello'", tokens[1]:Text)
    Xunit.Assert.Equal(XTokenType.NUMERIC_CONST, tokens[5]:Type)
    Xunit.Assert.Equal("1.5e-3", tokens[5]:Text)
    Xunit.Assert.Equal(XTokenType.NUMERIC_CONST, tokens[9]:Type)
    Xunit.Assert.Equal("2.5E+2", tokens[9]:Text)
    VAR xbaseTokens := XbaseLexer{"'a' + 'bc'"}:AllTokens()
    Xunit.Assert.Equal(3, xbaseTokens:Count)
    Xunit.Assert.Equal("'a'", xbaseTokens[0]:Text)
    Xunit.Assert.Equal("'bc'", xbaseTokens[2]:Text)
    VAR eosToken := XToken{nLexer, XTokenType.EOS, 6, 0, NULL, XChannel.Default}
    Xunit.Assert.Equal(XTokenType.EOS, eosToken:Type)
    Xunit.Assert.Equal(0, eosToken:Length)
    Xunit.Assert.Equal("", eosToken:Text)

    CREATE CURSOR lex_src (Id I)
    INSERT INTO lex_src VALUES (1)
    SELECT 1.5e-3 AS SmallNum, 2.5E+2 AS BigNum FROM lex_src INTO CURSOR lex_res
    VerifyTable(1, "Signed scientific notation literals in SELECT", TRUE, {{0.0015, 250.0}})
    USE IN lex_src

    VAR parentMap := Dictionary<STRING, STRING>{StringComparer.OrdinalIgnoreCase}
    parentMap["p"] := "parent_tbl"
    parentMap["shared"] := "parent_shared"
    VAR childMap := Dictionary<STRING, STRING>{StringComparer.OrdinalIgnoreCase}
    childMap["c"] := "child_tbl"
    childMap["shared"] := "child_shared"
    VAR scope := SqlAliasScope{childMap, SqlAliasScope{parentMap}}
    Xunit.Assert.Equal(3, scope:Count)
    Xunit.Assert.Equal("child_shared", scope["shared"])
    Xunit.Assert.Equal("parent_tbl", scope["p"])
    Xunit.Assert.Equal(3, scope:Keys:Count)
    Xunit.Assert.Equal(3, scope:Values:Count)
    VAR enumerated := Dictionary<STRING, STRING>{StringComparer.OrdinalIgnoreCase}
    FOREACH VAR kv IN scope
        enumerated[kv:Key] := kv:Value
    NEXT
    Xunit.Assert.Equal(3, enumerated:Count)
    Xunit.Assert.Equal("child_shared", enumerated["shared"])
    Xunit.Assert.Equal("parent_tbl", enumerated["p"])
    Xunit.Assert.Equal("child_tbl", enumerated["c"])

    // Keep enabled variable asserted meaningfully (used by both Theory modes).
    Xunit.Assert.Equal(EmbeddedSqlRuntimeOptions.OptimizationsEnabled(), enabled)
    RETURN

FUNCTION TestVfpRuntimeIsolationFixes() AS VOID
    // 1. IndexSeek targeting non-current uArea (both lMovePointer = .F. and .T.,
    //    preserving record pointer including BOF/EOF, order, and caller workarea).
    CREATE CURSOR seek_other (Id I, Name C(10))
    INSERT INTO seek_other VALUES (10, "Ten")
    INSERT INTO seek_other VALUES (20, "Twenty")
    INSERT INTO seek_other VALUES (30, "Thirty")
    DbSelectArea("seek_other")
    Xunit.Assert.True(DbCreateOrder("id_tag",, "Id"))
    Xunit.Assert.True(DbCreateOrder("name_tag",, "Name"))
    OrdSetFocus("id_tag")
    DbGoTo(1)

    CREATE CURSOR seek_curr (Id I)
    INSERT INTO seek_curr VALUES (999)
    DbSelectArea("seek_curr")
    VAR callerArea := Select()

    // Hit with lMovePointer = .F.: must search seek_other (NOT seek_curr), restore order & recno & area.
    Xunit.Assert.True(IndexSeek("Twenty    ", FALSE, "seek_other", "name_tag"))
    Xunit.Assert.Equal(callerArea, Select())
    Xunit.Assert.Equal(1u, ("seek_other")->RecNo())
    Xunit.Assert.Equal("ID_TAG", ("seek_other")->OrdName():ToUpperInvariant())

    // Miss with lMovePointer = .F. from EOF: must stay at EOF on seek_other.
    DbSelectArea("seek_other")
    DbGoBottom()
    DbSkip(1)
    Xunit.Assert.True(Eof())
    DbSelectArea("seek_curr")
    Xunit.Assert.False(IndexSeek("Missing   ", FALSE, "seek_other", "name_tag"))
    Xunit.Assert.Equal(callerArea, Select())
    Xunit.Assert.True(("seek_other")->Eof())
    Xunit.Assert.Equal("ID_TAG", ("seek_other")->OrdName():ToUpperInvariant())

    // Hit with lMovePointer = .T.: moves seek_other to row 2, restores order & caller workarea.
    Xunit.Assert.True(IndexSeek("Twenty    ", TRUE, "seek_other", "name_tag"))
    Xunit.Assert.Equal(callerArea, Select())
    Xunit.Assert.Equal(2u, ("seek_other")->RecNo())
    Xunit.Assert.Equal("ID_TAG", ("seek_other")->OrdName():ToUpperInvariant())

    // Seek() and KeyMatch() targeting non-current area also restore order & caller area.
    Xunit.Assert.True(Seek(30, "seek_other", "id_tag"))
    Xunit.Assert.Equal(callerArea, Select())
    Xunit.Assert.Equal(3u, ("seek_other")->RecNo())
    Xunit.Assert.True(KeyMatch("Ten       ", 2, "seek_other"))
    Xunit.Assert.Equal(callerArea, Select())
    Xunit.Assert.Equal(3u, ("seek_other")->RecNo())
    Xunit.Assert.Equal("ID_TAG", ("seek_other")->OrdName():ToUpperInvariant())

    USE IN seek_curr
    USE IN seek_other

    // 2. Lock() with 0 args, 1 arg (alias / area), and 2 args (record list + alias / NIL).
    PRIVATE pcLockPath := Path.Combine(SetDefault(), "lock_tbl.dbf")
    CREATE TABLE (pcLockPath) FREE (Id I)
    INSERT INTO lock_tbl VALUES (1)
    INSERT INTO lock_tbl VALUES (2)
    INSERT INTO lock_tbl VALUES (3)
    USE IN lock_tbl
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", pcLockPath, "lock_tbl", TRUE, FALSE))
    DbGoTo(1)
    Xunit.Assert.True(Lock())
    Xunit.Assert.True(IsRLocked(1))
    DbUnlock()

    CREATE CURSOR lock_other (Id I)
    INSERT INTO lock_other VALUES (10)
    DbSelectArea("lock_other")
    Xunit.Assert.True(Lock("lock_tbl"))
    Xunit.Assert.True(IsRLocked(1, "lock_tbl"))
    ("lock_tbl")->DbUnlock()

    Xunit.Assert.True(Lock("1,3", "lock_tbl"))
    Xunit.Assert.True(IsRLocked(1, "lock_tbl"))
    Xunit.Assert.False(IsRLocked(2, "lock_tbl"))
    Xunit.Assert.True(IsRLocked(3, "lock_tbl"))
    ("lock_tbl")->DbUnlock()

    DbSelectArea("lock_tbl")
    Xunit.Assert.True(Lock("2,3", NIL))
    Xunit.Assert.True(IsRLocked(2))
    Xunit.Assert.True(IsRLocked(3))
    DbUnlock()
    USE IN lock_other
    USE IN lock_tbl

    // 3. Multi-pattern FIELDS EXCEPT in COPY TO (__DbFieldWild) excludes ALL patterns without duplicates.
    CREATE CURSOR exc_src (Alpha I, Apex I, Beta I, Bravo I, Gamma I, Delta I)
    INSERT INTO exc_src VALUES (1, 2, 3, 4, 5, 6)
    DbSelectArea("exc_src")
    VAR filteredFields := __DbFieldWild("", "a*, b*", TRUE)
    Xunit.Assert.Equal(2u, ALen(filteredFields))
    Xunit.Assert.Equal("GAMMA", (STRING)filteredFields[1])
    Xunit.Assert.Equal("DELTA", (STRING)filteredFields[2])

    VAR copyOutPath := Path.Combine(SetDefault(), "exc_copy.dbf")
    Xunit.Assert.True(DbCopyFox(copyOutPath, "dbf", filteredFields, NIL, NIL, NIL, NIL, FALSE, NIL, NIL, NIL, FALSE, FALSE))
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", copyOutPath, "exc_copy", FALSE, FALSE))
    Xunit.Assert.Equal(2u, FCount())
    Xunit.Assert.Equal("GAMMA", FieldName(1), StringComparer.OrdinalIgnoreCase)
    Xunit.Assert.Equal("DELTA", FieldName(2), StringComparer.OrdinalIgnoreCase)
    USE IN exc_copy
    USE IN exc_src
    RETURN

FUNCTION TestTokenTypeRuntimeAndIndexBehavior() AS VOID
    // 1. SqlIndexHelper.IsNotDeletedCondition uses promoted FN_DELETED token.
    Xunit.Assert.True(SqlIndexHelper.IsNotDeletedCondition("!DELETED()"))
    Xunit.Assert.True(SqlIndexHelper.IsNotDeletedCondition("NOT DELETED()"))
    Xunit.Assert.True(SqlIndexHelper.IsNotDeletedCondition(".NOT. DELETED()"))
    Xunit.Assert.True(SqlIndexHelper.IsNotDeletedCondition("(!DELETED())"))
    Xunit.Assert.False(SqlIndexHelper.IsNotDeletedCondition("DELETED()"))
    Xunit.Assert.False(SqlIndexHelper.IsNotDeletedCondition("!DELETED(1)"))
    Xunit.Assert.False(SqlIndexHelper.IsNotDeletedCondition("!CUSTOM()"))

    // 2. SqlIndexHelper allowlist rejects volatile/UDF composite CDX tags while accepting pure ones.
    CREATE CURSOR tok_idx (Id I, Code C(4))
    INSERT INTO tok_idx VALUES (1, "ab  ")
    INSERT INTO tok_idx VALUES (2, "cd  ")
    DbSelectArea("tok_idx")
    Xunit.Assert.True(DbCreateOrder("bad_eval",, "UPPER(Code) + EVALUATE('Code')"))
    Xunit.Assert.True(DbCreateOrder("bad_date",, "UPPER(Code) + DTOS(DATE())"))
    Xunit.Assert.True(DbCreateOrder("bad_sel",, "UPPER(Code) + STR(SELECT(), 2)"))
    Xunit.Assert.True(DbCreateOrder("bad_udf",, "UPPER(Code) + TokenIndexTestUdf(Code)"))
    Xunit.Assert.Null(SqlIndexHelper.FindMatchingOrder("tok_idx", "UPPER(CODE)", FALSE, 4, FALSE, FALSE, FALSE))

    Xunit.Assert.True(DbCreateOrder("ok_dt",, "UPPER(Code) + DTOS(DATE(2025, 1, 1))"))
    VAR pureMatch := SqlIndexHelper.FindMatchingOrder("tok_idx", "UPPER(CODE)", FALSE, 4, FALSE, FALSE, FALSE)
    Xunit.Assert.NotNull(pureMatch)
    Xunit.Assert.Equal(SqlIndexMatchKind.CompositePrefix, pureMatch:MatchKind)
    USE IN tok_idx

    // 3. End-to-end execution of promoted LIKE(), SELECT(), CAST() target types,
    //    and queries referencing columns named after promoted SQL/function words.
    CREATE CURSOR tok_rt (Id I, Name C(8))
    INSERT INTO tok_rt VALUES (1, "Alpha   ")
    INSERT INTO tok_rt VALUES (2, "Beta    ")
    __SqlSelect("SELECT Id, LIKE('A*', Name) AS MatchFlag, SELECT() AS CurArea, " + ;
        "CAST(Id AS INTEGER) AS IntId, CAST(Name AS CHARACTER(3)) AS ShortName " + ;
        "FROM tok_rt WHERE LIKE('A*', Name) OR Name LIKE 'B%' ORDER BY Id INTO CURSOR tok_rt_res")
    Xunit.Assert.Equal(2u, RecCount())
    VAR rtRdd := RuntimeState.DataSession:CurrentWorkarea
    Xunit.Assert.Equal(DbFieldType.Logic, rtRdd:GetField(2):FieldType)
    Xunit.Assert.Equal(1, rtRdd:GetField(2):Length)
    Xunit.Assert.Equal(DbFieldType.Integer, rtRdd:GetField(4):FieldType)
    Xunit.Assert.Equal(DbFieldType.Character, rtRdd:GetField(5):FieldType)
    Xunit.Assert.Equal(3, rtRdd:GetField(5):Length)
    DbGoTop()
    Xunit.Assert.Equal(1, (INT)FieldGet(1))
    Xunit.Assert.True((LOGIC)FieldGet(2))
    Xunit.Assert.True((INT)FieldGet(3) > 0)
    Xunit.Assert.Equal(1, (INT)FieldGet(4))
    Xunit.Assert.Equal("Alp", (STRING)FieldGet(5))
    DbSkip(1)
    Xunit.Assert.Equal(2, (INT)FieldGet(1))
    Xunit.Assert.False((LOGIC)FieldGet(2))
    Xunit.Assert.Equal("Bet", (STRING)FieldGet(5))
    USE IN tok_rt_res
    USE IN tok_rt

    CREATE CURSOR tok_ids (date D, upper C(6), deleted L, nodup L, remote L, file C(4), plain L)
    INSERT INTO tok_ids VALUES (SToD("20250615"), "hello ", .F., .T., .F., "doc ", .T.)
    __SqlSelect("SELECT date, upper, deleted, nodup, remote, file, plain, " + ;
        "UPPER(upper) AS up2, !DELETED() AS alive FROM tok_ids INTO CURSOR tok_ids_res")
    VerifyTable(1, "Promoted words remain valid column names alongside built-in calls", TRUE, ;
        {{SToD("20250615"), "hello ", .F., .T., .F., "doc ", .T., "HELLO ", .T.}})
    USE IN tok_ids
    RETURN

FUNCTION TokenIndexTestUdf(cVal AS STRING) AS STRING
    RETURN cVal
