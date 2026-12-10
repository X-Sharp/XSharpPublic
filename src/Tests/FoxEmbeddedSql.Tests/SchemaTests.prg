USING System
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

FUNCTION TestCreate() AS VOID
    TRY
    CREATE TABLE Salesman ;
        (SalesID c(6), ;
        SaleName Character(20) )

    IF Used()
        INSERT INTO Salesman VALUES ("1", "Robert")
        INSERT INTO Salesman VALUES ("2", "Fabrice")
        INSERT INTO Salesman VALUES ("3", "Chris")
        INSERT INTO Salesman VALUES ("4", "Nikos")

        // Verify data was inserted
        GO TOP
        IF Alias() != "SALESMAN"
            THROW Exception{"Failed: Expected alias SALESMAN"}
        ENDIF
        VerifyTable(4, "Failed: Expected 4 records in Salesman table", TRUE)
    ELSE
        THROW Exception{"Failed: Table not open"}
    ENDIF

    CREATE CURSOR employee ;
        (EmpID N(5), Name Character(20), DOB D, Address c( 30 ) , City c(30), ;
        PostalCode c(10), OfficeNo c(8) NULL, Salary Numeric(10 , 2 ),  Specialty Memo)

    IF Used()
        INSERT INTO Employee(EmpId, Name) VALUES (1, "Nikos")
        m.Address = "Zuukerweg"
        m.EmpId = 10
        m.Name  = "Robert"
        INSERT INTO employee FROM Memvar

        LOCAL obj as object
        OBJ = CREATEOBJECT("Empty")
        = AddProperty(obj,"EmpId", 42)
        = AddProperty(obj,"Name", "Fabrice")
        INSERT INTO employee FROM NAME obj

        Dimension values[3]
        values[1] = 100
        values[2] = "Chris"
        values[3] = ToDay()
        INSERT INTO employee FROM ARRAY values

        // Verify data
        GO TOP
        IF Alias() != "EMPLOYEE"
            THROW Exception{"Failed: Expected alias EMPLOYEE"}
        ENDIF
        VerifyTable(4, "Failed: Expected 4 records in Employee table", TRUE)
    ELSE
        THROW Exception{"Failed: Table not open"}
    ENDIF

    FINALLY
        CleanupSalesmanTable()
    END TRY

    RETURN

FUNCTION TestMemoPointerLayout() AS VOID
    LOCAL vfpTablePath := System.IO.Path.Combine(SetDefault(), "VfpMemoLayout.dbf") AS STRING
    LOCAL legacyTablePath := System.IO.Path.Combine(SetDefault(), "LegacyMemoLayout.dbf") AS STRING

    CREATE TABLE (vfpTablePath) FREE (Id I, Notes M NULL)
    LOCAL vfpAlias := Alias() AS STRING
    Xunit.Assert.Equal(4, (INT)DbStruct()[2][3])
    INSERT INTO VfpMemoLayout VALUES (1, "short memo")
    INSERT INTO VfpMemoLayout VALUES (2, .NULL.)
    INSERT INTO VfpMemoLayout VALUES (3, REPLICATE("x", 4096))
    INSERT INTO VfpMemoLayout VALUES (4, "")
    INSERT INTO VfpMemoLayout VALUES (5, "memo to clear")
    DbGoTop()
    Xunit.Assert.Equal("short memo", (STRING)FieldGet(2))
    FieldPut(2, "replaced memo")
    DbCommit()
    Xunit.Assert.Equal("replaced memo", (STRING)FieldGet(2))
    DbGoTo(3)
    Xunit.Assert.Equal(4096, ((STRING)FieldGet(2)):Length)
    DbGoTo(5)
    FieldPut(2, NULL)
    DbCommit()
    Xunit.Assert.True(IsNull(FieldGet(2)))
    DbCloseArea(vfpAlias)

    CREATE CURSOR VfpMemoCursor (Id I, Notes M)
    Xunit.Assert.Equal(4, (INT)DbStruct()[2][3])
    DbCloseArea("VfpMemoCursor")

    AssertFirstMemoPointer(vfpTablePath)

    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", vfpTablePath, "VfpMemoLayout", FALSE, FALSE))
    Xunit.Assert.Equal(4, (INT)DbStruct()[2][3])
    DbGoTop()
    Xunit.Assert.Equal("replaced memo", (STRING)FieldGet(2))
    DbGoTo(2)
    Xunit.Assert.True(IsNull(FieldGet(2)))
    DbGoTo(3)
    Xunit.Assert.Equal(4096, ((STRING)FieldGet(2)):Length)
    DbGoTo(4)
    Xunit.Assert.False(IsNull(FieldGet(2)))
    Xunit.Assert.Equal("", (STRING)FieldGet(2))
    DbGoTo(5)
    Xunit.Assert.True(IsNull(FieldGet(2)))
    DbCloseArea("VfpMemoLayout")

    Xunit.Assert.True(DbCreate(legacyTablePath, ;
        {{"Id", "I", 4, 0}, {"LegacyNotes", "M", 10, 0}}, "DBFVFP", TRUE, "LegacyMemoLayout"))
    DbAppend()
    FieldPut(1, 1)
    FieldPut(2, "legacy memo")
    DbCommit()
    Xunit.Assert.Equal(10, (INT)DbStruct()[2][3])

    // A rebuild keeps the existing ten-byte field while a newly declared memo
    // field receives VFP's four-byte layout.
    ALTER TABLE LegacyMemoLayout ADD COLUMN AddedNotes M
    Xunit.Assert.Equal(10, (INT)DbStruct()[2][3])
    Xunit.Assert.Equal(4, (INT)DbStruct()[3][3])
    DbGoTop()
    Xunit.Assert.Equal(1, (INT)FieldGet(1))
    Xunit.Assert.Equal("legacy memo", (STRING)FieldGet(2))
    FieldPut(3, "new memo")
    DbCommit()
    DbCloseArea("LegacyMemoLayout")
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", legacyTablePath, "LegacyMemoLayout", FALSE, FALSE))
    Xunit.Assert.Equal(10, (INT)DbStruct()[2][3])
    Xunit.Assert.Equal(4, (INT)DbStruct()[3][3])
    DbGoTop()
    VAR legacyId := (INT)FieldGet(1)
    VAR legacyNotes := (STRING)FieldGet(2)
    VAR addedNotes := (STRING)FieldGet(3)
    Xunit.Assert.Equal(1, legacyId)
    Xunit.Assert.Equal("legacy memo", legacyNotes)
    Xunit.Assert.Equal("new memo", addedNotes)
    DbCloseArea("LegacyMemoLayout")

    // Explicit create-and-copy conversion for a legacy table that must be
    // exchanged with VFP. Recreating indexes and DBC metadata remains separate.
    CREATE TABLE VfpMemoMigration FREE (Id I, LegacyNotes M, AddedNotes M)
    Xunit.Assert.Equal(4, (INT)DbStruct()[2][3])
    Xunit.Assert.Equal(4, (INT)DbStruct()[3][3])
    DbAppend()
    FieldPut(1, legacyId)
    FieldPut(2, legacyNotes)
    FieldPut(3, addedNotes)
    DbCommit()
    DbGoTop()
    Xunit.Assert.Equal(1, (INT)FieldGet(1))
    Xunit.Assert.Equal("legacy memo", (STRING)FieldGet(2))
    Xunit.Assert.Equal("new memo", (STRING)FieldGet(3))

    TestLegacyDriverMemoPointers()
    RETURN

FUNCTION AssertFirstMemoPointer(path AS STRING) AS VOID
    LOCAL headerBytes := BYTE[]{2} AS BYTE[]
    LOCAL recordBytes := BYTE[]{10} AS BYTE[]
    LOCAL pointerValue AS LONG
    BEGIN USING VAR stream := System.IO.FileStream{path, System.IO.FileMode.Open, ;
        System.IO.FileAccess.Read, System.IO.FileShare.ReadWrite}
        stream:Position := 8
        Xunit.Assert.Equal(2, stream:Read(headerBytes, 0, headerBytes:Length))
        VAR headerLength := BitConverter.ToUInt16(headerBytes, 0)
        // This VFP table has a deletion byte, a four-byte integer, a four-byte memo pointer, and one null flag.
        stream:Position := headerLength
        Xunit.Assert.Equal(recordBytes:Length, stream:Read(recordBytes, 0, recordBytes:Length))
        pointerValue := BitConverter.ToInt32(recordBytes, 5)
        Xunit.Assert.True(pointerValue > 0, "The memo block pointer should be nonzero; record bytes: " + BitConverter.ToString(recordBytes))
    END USING
    RETURN

FUNCTION TestLegacyDriverMemoPointers() AS VOID
    FOREACH VAR driver IN <STRING>{"DBFDBT", "DBFNTX", "DBFCDX"}
        LOCAL path := System.IO.Path.Combine(SetDefault(), driver + "MemoLayout.dbf") AS STRING
        LOCAL aliasName := driver + "MemoLayout" AS STRING
        Xunit.Assert.True(DbCreate(path, {{"Notes", "M", 10, 0}}, driver, TRUE, aliasName))
        Xunit.Assert.Equal(10, (INT)DbStruct()[1][3])
        DbAppend()
        FieldPut(1, "unchanged pointer layout")
        DbCommit()
        DbCloseArea(aliasName)
        Xunit.Assert.True(DbUseArea(TRUE, driver, path, aliasName, FALSE, FALSE))
        Xunit.Assert.Equal(10, (INT)DbStruct()[1][3])
        DbGoTop()
        Xunit.Assert.Equal("unchanged pointer layout", (STRING)FieldGet(1))
        DbCloseArea(aliasName)
    NEXT
    RETURN

FUNCTION TestCreateKeys() AS VOID
    VAR cdxPath := System.IO.Path.Combine(SetDefault(), "legacycdx.dbf")
    Xunit.Assert.True(DbCreate(cdxPath, {{"id", "N", 8, 0}}, "DBFCDX", TRUE, "legacycdx"))
    INDEX ON id TAG ordinary
    INDEX ON id TAG uniqueid UNIQUE
    INDEX ON id TAG manualid CUSTOM
    USE IN legacycdx
    Xunit.Assert.True(DbUseArea(TRUE, "DBFCDX", cdxPath, "legacycdx", TRUE, FALSE))
    Xunit.Assert.True((LOGIC)DbOrderInfo(XSharp.RDD.Enums.DbOrder_Info.DBOI_CUSTOM, NIL, "manualid"))
    Xunit.Assert.False((LOGIC)DbOrderInfo(XSharp.RDD.Enums.DbOrder_Info.DBOI_CANDIDATE, NIL, "manualid"))
    INSERT INTO legacycdx VALUES (7)
    INSERT INTO legacycdx VALUES (7)
    OrdSetFocus("ordinary")
    Xunit.Assert.True(DbSeek(7))
    Xunit.Assert.Equal(2, (INT)RecCount())
    USE IN legacycdx

    TRY
        CREATE CURSOR primary_cursor (id I PRIMARY KEY)
        Xunit.Assert.True(FALSE, "Expected cursor PRIMARY KEY rejection")
    CATCH ex AS Error
        Xunit.Assert.Equal(1580u, ex:SubCode)
    END TRY
    CREATE CURSOR keyrows (id I NULL UNIQUE, quantity_value I DEFAULT 5, UNIQUE STR(quantity_value, 8) TAG qtykey)
    INSERT INTO keyrows VALUES (1, 7)
    INSERT INTO keyrows (id) VALUES (2)
    TRY
        INSERT INTO keyrows VALUES (1, 8)
        Xunit.Assert.True(FALSE, "Expected duplicate rejection")
    CATCH ex AS Error
        Xunit.Assert.Equal(1884u, ex:SubCode)
    END TRY
    TRY
        INSERT INTO keyrows VALUES (NULL, 8)
        Xunit.Assert.True(FALSE, "Expected NULL key rejection")
    CATCH ex AS Error
        Xunit.Assert.Equal(1886u, ex:SubCode)
    END TRY
    Xunit.Assert.Equal(2, (INT)RecCount())
    TRY
        UPDATE keyrows SET id = 3, quantity_value = 7 WHERE id == 2
        Xunit.Assert.True(FALSE, "Expected duplicate expression key rejection")
    CATCH ex AS Error
        Xunit.Assert.Equal(1884u, ex:SubCode)
    END TRY
    GO 2
    Xunit.Assert.Equal(2, (INT)FieldGet(1))
    Xunit.Assert.Equal(5, (INT)FieldGet(2))
    UPDATE keyrows SET quantity_value = 5 WHERE id == 2
    GO 1
    DELETE
    SetDeleted(TRUE)
    TRY
        INSERT INTO keyrows VALUES (1, 8)
        Xunit.Assert.True(FALSE, "Expected deleted row to retain its key")
    CATCH ex AS Error
        Xunit.Assert.Equal(1884u, ex:SubCode)
    END TRY
    SetDeleted(FALSE)
    Xunit.Assert.True(OrdListRebuild())
    INDEX ON id TAG manualkey CUSTOM
    GO 2
    VAR oldPath := (STRING)DbInfo(DBI_FULLPATH)
    CREATE CURSOR rollback_peer (id I)
    VAR autoOpen := RuntimeState.AutoOpen
    TRY
        RuntimeState.AutoOpen := FALSE
        CREATE CURSOR keyrows (id I, UNIQUE missing_key TAG badkey)
        Xunit.Assert.True(FALSE, "Expected invalid key expression")
    CATCH AS Error
        Xunit.Assert.Equal("ROLLBACK_PEER", Alias())
        Xunit.Assert.True(Used("keyrows"))
        Xunit.Assert.Equal(2, (INT)RecCount("keyrows"))
    FINALLY
        RuntimeState.AutoOpen := autoOpen
    END TRY
    SELECT keyrows
    Xunit.Assert.Equal(2, (INT)RecNo())
    Xunit.Assert.True((LOGIC)DbOrderInfo(XSharp.RDD.Enums.DbOrder_Info.DBOI_CUSTOM, NIL, "manualkey"))
    TRY
        INSERT INTO keyrows VALUES (2, 8)
        Xunit.Assert.True(FALSE, "Expected restored field key to reject the duplicate")
    CATCH ex AS Error
        Xunit.Assert.Equal(1884u, ex:SubCode)
    END TRY
    TRY
        INSERT INTO keyrows VALUES (3, 5)
        Xunit.Assert.True(FALSE, "Expected restored expression key to reject the duplicate")
    CATCH ex AS Error
        Xunit.Assert.Equal(1884u, ex:SubCode)
    END TRY
    INSERT INTO keyrows VALUES (3, 8)
    CREATE CURSOR keyrows (replacement I)
    Xunit.Assert.Equal(0, (INT)RecCount())
    Xunit.Assert.False(System.IO.File.Exists(oldPath))
    Xunit.Assert.False(System.IO.File.Exists(System.IO.Path.ChangeExtension(oldPath, ".cdx")))

    TRY
        CREATE TABLE ambiguous_key FREE (id I UNIQUE)
        Xunit.Assert.True(FALSE, "Expected free-table UNIQUE rejection")
    CATCH ex AS Error
        Xunit.Assert.Contains("require a database table", ex:Message)
        Xunit.Assert.False(Used("ambiguous_key"))
    END TRY

    VAR databasePath := System.IO.Path.Combine(SetDefault(), "KeySchema.dbc")
    Xunit.Assert.True(XSharp.RDD.Dbc.Create(databasePath))
    Xunit.Assert.True(XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE))
    XSharp.RDD.Dbc.Select("KeySchema")
    CREATE TABLE keyfree (id I UNIQUE)
    INSERT INTO keyfree VALUES (1)
    VAR freePath := (STRING)DbInfo(DBI_FULLPATH)
    USE IN keyfree
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", freePath, "keyfree", TRUE, FALSE))
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", freePath, "keypeer", TRUE, FALSE))
    INSERT INTO keyfree VALUES (2)
    TRY
        INSERT INTO keypeer VALUES (2)
        Xunit.Assert.True(FALSE, "Expected candidate tag enforcement after reopen")
    CATCH ex AS Error
        Xunit.Assert.Equal(1884u, ex:SubCode)
    END TRY
    Xunit.Assert.Equal(2, (INT)RecCount())

    CREATE TABLE keytable (id I PRIMARY KEY, long_code_value C(8), ;
        UNIQUE long_code_value TAG code COLLATE "GENERAL")
    VAR entry := XSharp.RDD.DbcManager.ActiveDatabase:FindTable("keytable")
    Xunit.Assert.Equal("id", entry:Properties:GetValue<STRING>(XSharp.RDD.DatabasePropertyType.PrimaryKey), StringComparer.OrdinalIgnoreCase)
    Xunit.Assert.Equal(2, entry:Indexes:Count)
    INSERT INTO keytable VALUES (1, "abc")
    TRY
        INSERT INTO keytable VALUES (1, "different")
        Xunit.Assert.True(FALSE, "Expected duplicate primary key rejection")
    CATCH ex AS Error
        Xunit.Assert.Equal(1884u, ex:SubCode)
    END TRY
    TRY
        INSERT INTO keytable VALUES (2, "ABC")
        Xunit.Assert.True(FALSE, "Expected collation equivalent key rejection")
    CATCH ex AS Error
        Xunit.Assert.Equal(1884u, ex:SubCode)
    END TRY
    Xunit.Assert.Equal(1, (INT)RecCount())
    INDEX ON long_code_value TAG manualkey CUSTOM
    VAR keyedPath := (STRING)DbInfo(DBI_FULLPATH)
    USE IN keytable
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", keyedPath, "keytable", FALSE, FALSE))
    Xunit.Assert.True((LOGIC)DbOrderInfo(XSharp.RDD.Enums.DbOrder_Info.DBOI_CUSTOM, NIL, "manualkey"))
    Xunit.Assert.False((LOGIC)DbOrderInfo(XSharp.RDD.Enums.DbOrder_Info.DBOI_CANDIDATE, NIL, "manualkey"))
    INSERT INTO keytable VALUES (2, "xyz")
    Xunit.Assert.Equal(2, (INT)RecCount())
    DbCloseArea("keytable")

    CREATE TABLE short_keys (id I PRIMARY KEY, code C(8), UNIQUE code TAG code)
    DbAppend()
    FieldPut(1, 1)
    FieldPut(2, "one")
    DbAppend()
    FieldPut(1, 2)
    FieldPut(2, "two")
    VAR shortKeysPath := (STRING)DbInfo(DBI_FULLPATH)
    DbCloseArea("short_keys")
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", shortKeysPath, "short_keys", TRUE, FALSE))
    Xunit.Assert.True(DbSetIndex(System.IO.Path.ChangeExtension(shortKeysPath, ".cdx")))
    DbSetOrder(1)
    // VFP keeps the appended row and earlier fields when a candidate-key FieldPut fails.
    DbAppend()
    FieldPut(1, 3)
    RuntimeState.LastRddError := NULL
    VAR shortKeyRejected := FALSE
    TRY
        FieldPut(2, "one")
    CATCH AS Error
        shortKeyRejected := TRUE
    END TRY
    IF !shortKeyRejected .AND. RuntimeState.LastRddError != NULL
        shortKeyRejected := TRUE
    ENDIF
    Xunit.Assert.True(shortKeyRejected, "A direct FieldPut duplicating a persisted candidate key must fail")
    RuntimeState.LastRddError := NULL
    DbCommit()
    Xunit.Assert.Equal(3, (INT)RecCount())
    DbGoTo(3)
    Xunit.Assert.Equal(3, (INT)FieldGet(1))
    Xunit.Assert.Equal("", AllTrim((STRING)FieldGet(2)))
    RuntimeState.LastRddError := NULL
    FieldPut(2, "three")
    DbCommit()
    Xunit.Assert.Equal("three", AllTrim((STRING)FieldGet(2)))
    Xunit.Assert.Equal(3, (INT)RecCount())
    RETURN

FUNCTION TestCreateRelationships() AS VOID
    VAR databasePath := System.IO.Path.Combine(SetDefault(), "rel_catalog.dbc")
    Xunit.Assert.True(XSharp.RDD.Dbc.Create(databasePath))
    Xunit.Assert.True(XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE))
    XSharp.RDD.Dbc.Select("rel_catalog")
    CREATE TABLE rel_parent (id I PRIMARY KEY, code I UNIQUE)
    CREATE TABLE rel_child (pid I REFERENCES rel_parent, otherid I, ;
        FOREIGN KEY otherid TAG otherkey NODUP REFERENCES rel_parent TAG code)
    VAR childPath := (STRING)DbInfo(DBI_FULLPATH)
    CLOSE DATABASES
    Xunit.Assert.True(XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE))
    XSharp.RDD.Dbc.Select("rel_catalog")
    VAR database := XSharp.RDD.DbcManager.ActiveDatabase
    VAR child := database:FindTable("rel_child")
    Xunit.Assert.Equal(2, child:Relations:Count)
    VAR relation := child:Relations:Find({item => item:ChildTag == "pid"})
    Xunit.Assert.NotNull(relation)
    Xunit.Assert.Equal("rel_parent", relation:ParentTable)
    Xunit.Assert.Equal("id", relation:ParentTag)
    Xunit.Assert.Equal("", relation:RIInfo)
    Xunit.Assert.Equal("code", child:Relations:Find({item => item:ChildTag == "otherkey"}):ParentTag)
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", childPath, "rel_child", FALSE, FALSE))
    INSERT INTO rel_child VALUES (99, 1)
    INSERT INTO rel_child VALUES (99, 2)
    TRY
        INSERT INTO rel_child VALUES (100, 2)
        Xunit.Assert.True(FALSE, "Expected NODUP to reject the duplicate child key")
    CATCH ex AS Error
        Xunit.Assert.Equal(1884u, ex:SubCode)
    END TRY
    XUnit.Assert.Equal(2, (INT)RecCount())
    TRY
        CREATE TABLE rel_bad (pid I REFERENCES rel_parent TAG nonexistent)
        Xunit.Assert.True(FALSE, "Expected missing parent tag rejection")
    CATCH ex AS Error
        Xunit.Assert.Contains("nonexistent", ex:Message)
    END TRY
    Xunit.Assert.Null(database:FindTable("rel_bad"))
    VAR folder := System.IO.Path.GetDirectoryName(childPath)
    Xunit.Assert.Empty(System.IO.Directory.GetFiles(folder, "rel_bad.*"))
    TRY
        CREATE TABLE rel_bad (pid I, FOREIGN KEY absent TAG missingkey REFERENCES rel_parent)
        Xunit.Assert.True(FALSE, "Expected invalid child expression rejection")
    CATCH ex AS Error
        Xunit.Assert.NotNull(ex)
    END TRY
    Xunit.Assert.Null(database:FindTable("rel_bad"))
    Xunit.Assert.Empty(System.IO.Directory.GetFiles(folder, "rel_bad.*"))
    TRY
        CREATE TABLE rel_bad FREE (pid I REFERENCES rel_parent)
        Xunit.Assert.True(FALSE, "Expected FREE relationship rejection")
    CATCH ex AS Error
        Xunit.Assert.Equal(1580u, ex:SubCode)
    END TRY
    Xunit.Assert.Equal("REL_CHILD", Alias(), StringComparer.OrdinalIgnoreCase)
    INSERT INTO rel_parent VALUES (99, 1)
    UPDATE rel_parent SET id = 100 WHERE id = 99
    DELETE FROM rel_parent WHERE id = 100
    SELECT rel_child
    GO TOP
    Xunit.Assert.Equal(99, (INT)FieldGet(1))
    TRY
        DROP TABLE rel_parent
        Xunit.Assert.True(FALSE, "Expected referenced parent removal rejection")
    CATCH ex AS Error
        Xunit.Assert.Equal(1577u, ex:SubCode)
    END TRY
    Xunit.Assert.Equal("REL_CHILD", Alias(), StringComparer.OrdinalIgnoreCase)
    USE IN rel_child
    DROP TABLE rel_child
    Xunit.Assert.Null(database:FindTable("rel_child"))
    RETURN

FUNCTION TestRestrictInsert() AS VOID
    VAR databasePath := System.IO.Path.Combine(SetDefault(), "ri_catalog.dbc")
    Xunit.Assert.True(XSharp.RDD.Dbc.Create(databasePath))
    Xunit.Assert.True(XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE))
    XSharp.RDD.Dbc.Select("ri_catalog")
    CREATE TABLE ri_parent (id I PRIMARY KEY)
    INSERT INTO ri_parent VALUES (7)
    INSERT INTO ri_parent VALUES (8)
    DELETE FROM ri_parent WHERE id = 8
    CREATE TABLE ri_child (pid I NULL DEFAULT 7 REFERENCES ri_parent, score I)
    INSERT INTO ri_child VALUES (90, 1)
    VAR childPath := (STRING)DbInfo(DBI_FULLPATH)
    VAR entry := XSharp.RDD.DbcManager.ActiveDatabase:FindTable("ri_child")
    entry:Relations[0]:RIInfo := "IIR"
    USE IN ri_child
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", childPath, "ri_child", FALSE, FALSE))
    INSERT INTO ri_child VALUES (91, 2)
    Xunit.Assert.Equal(2, (INT)RecCount())
    USE IN ri_child
    entry:Properties:Add(XSharp.RDD.DatabasePropertyType.InsertTrigger, "__ri_insert_ri_child()")
    entry:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_ri_child()")
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", childPath, "ri_child", FALSE, FALSE))
    Xunit.Assert.True(((XSharp.RDD.IVfpWriteRules)RuntimeState.Workareas:CurrentWorkarea):HasWriteRules, "Expected the DBC rule to activate")
    INSERT INTO ri_child (score) VALUES (3)
    INSERT INTO ri_child VALUES (7, 4)
    FOREACH VAR key IN <INT>{8, 99}
        TRY
            INSERT INTO ri_child VALUES (key, 5)
            Xunit.Assert.True(FALSE, "Expected Restrict Insert rejection for " + key:ToString())
        CATCH ex AS Error
            Xunit.Assert.Equal(1539u, ex:SubCode)
        END TRY
    NEXT
    TRY
        INSERT INTO ri_child VALUES (NULL, 5)
        Xunit.Assert.True(FALSE, "Expected a NULL key rejection")
    CATCH ex AS Error
        Xunit.Assert.Equal(1539u, ex:SubCode)
    END TRY
    VAR writeRules := (XSharp.RDD.IVfpWriteRules)RuntimeState.Workareas:CurrentWorkarea
    RuntimeState.LastRddError := NULL
    Xunit.Assert.False(writeRules:AppendValues({ => FieldPut(1, 99)}))
    Xunit.Assert.Equal(1539u, ((Error)RuntimeState.LastRddError):SubCode)
    RuntimeState.LastRddError := NULL
    GO 1
    Xunit.Assert.False(writeRules:EditRecord({ => FieldPut(1, 99)}))
    Xunit.Assert.Equal(1539u, ((Error)RuntimeState.LastRddError):SubCode)
    RuntimeState.LastRddError := NULL
    UPDATE ri_child SET score = 10 WHERE pid = 90
    TRY
        UPDATE ri_child SET pid = 99, score = 11 WHERE pid = 90
        Xunit.Assert.True(FALSE, "Expected the child-key change to fail")
    CATCH ex AS Error
        Xunit.Assert.Equal(1539u, ex:SubCode)
    END TRY
    SELECT ri_child
    GO 1
    Xunit.Assert.Equal(90, (INT)FieldGet(1))
    Xunit.Assert.Equal(10, (INT)FieldGet(2))
    Xunit.Assert.Equal(4, (INT)RecCount())
    FieldPut(1, 7)
    Xunit.Assert.Equal(7, (INT)FieldGet(1))
    USE IN ri_parent
    INSERT INTO ri_child VALUES (7, 6)
    Xunit.Assert.False(Used("ri_parent"))
    Xunit.Assert.Equal("ri_child", Alias(), StringComparer.OrdinalIgnoreCase)
    APPEND BLANK
    Xunit.Assert.Equal(7, (INT)FieldGet(1))

    CREATE TABLE ri_text (id C(4) UNIQUE COLLATE "GENERAL")
    INSERT INTO ri_text VALUES ("ABCD")
    INSERT INTO ri_text VALUES ("")
    CREATE TABLE ri_textref (pid C(4) REFERENCES ri_text TAG id)
    VAR textPath := (STRING)DbInfo(DBI_FULLPATH)
    VAR textEntry := XSharp.RDD.DbcManager.ActiveDatabase:FindTable("ri_textref")
    textEntry:Relations[0]:RIInfo := "IIR"
    textEntry:Properties:Add(XSharp.RDD.DatabasePropertyType.InsertTrigger, "__ri_insert_ri_textref()")
    USE IN ri_textref
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", textPath, "ri_textref", FALSE, FALSE))
    INSERT INTO ri_textref VALUES ("abcd")
    INSERT INTO ri_textref VALUES ("")
    TRY
        INSERT INTO ri_textref VALUES ("AB")
        Xunit.Assert.True(FALSE, "Expected a padded prefix to fail")
    CATCH ex AS Error
        Xunit.Assert.Equal(1539u, ex:SubCode)
    END TRY
    Xunit.Assert.Equal(2, (INT)RecCount())
    RETURN

FUNCTION TestParentRestrictions() AS VOID
    VAR databasePath := System.IO.Path.Combine(SetDefault(), "parent_rules.dbc")
    Xunit.Assert.True(XSharp.RDD.Dbc.Create(databasePath))
    Xunit.Assert.True(XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE))
    XSharp.RDD.Dbc.Select("parent_rules")
    CREATE TABLE guarded_parent (id I PRIMARY KEY, label C(12))
    INSERT INTO guarded_parent VALUES (7, "original")
    INSERT INTO guarded_parent VALUES (8, "free")
    CREATE TABLE referencing_child (pid I REFERENCES guarded_parent)
    INSERT INTO referencing_child VALUES (7)
    INSERT INTO referencing_child VALUES (7)
    DELETE FROM referencing_child WHERE RECNO() = 1
    SELECT guarded_parent
    VAR parentPath := (STRING)DbInfo(DBI_FULLPATH)
    VAR database := XSharp.RDD.DbcManager.ActiveDatabase
    VAR parent := database:FindTable("guarded_parent")
    VAR relation := database:FindTable("referencing_child"):Relations[0]
    relation:RIInfo := "RRI"
    USE IN guarded_parent
    parent:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_guarded_parent()")
    parent:Properties:Add(XSharp.RDD.DatabasePropertyType.DeleteTrigger, "__ri_delete_guarded_parent()")
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", parentPath, "guarded_parent", FALSE, FALSE))
    UPDATE guarded_parent SET label = "allowed" WHERE id = 7
    TRY
        UPDATE guarded_parent SET id = 9, label = "rejected" WHERE id = 7
        Xunit.Assert.True(FALSE, "Expected Restrict Update to reject the changed key")
    CATCH ex AS Error
        Xunit.Assert.Contains("Update restrict", ex:Message)
    END TRY
    SELECT guarded_parent
    GO 1
    VAR rdd := RuntimeState.Workareas:CurrentWorkarea
    Xunit.Assert.False(rdd:PutValue(1, 9))
    RuntimeState.LastRddError := NULL
    Xunit.Assert.False(rdd:Delete())
    RuntimeState.LastRddError := NULL
    TRY
        DELETE FROM guarded_parent WHERE id = 7
        Xunit.Assert.True(FALSE, "Expected Restrict Delete to reject the parent deletion")
    CATCH ex AS Error
        Xunit.Assert.Contains("Delete restrict", ex:Message)
    END TRY
    SELECT guarded_parent
    GO 1
    Xunit.Assert.Equal(7, (INT)FieldGet(1))
    Xunit.Assert.Equal("allowed", ((STRING)FieldGet(2)):TrimEnd())
    Xunit.Assert.False(Deleted())
    UPDATE guarded_parent SET id = 10 WHERE id = 8
    DELETE FROM guarded_parent WHERE id = 10
    DELETE FROM referencing_child WHERE pid = 7
    USE IN referencing_child
    DELETE FROM guarded_parent WHERE id = 7
    Xunit.Assert.False(Used("referencing_child"))
    SELECT guarded_parent
    GO 1
    Xunit.Assert.True(Deleted())

    CREATE TABLE guarded_text (id C(4) PRIMARY KEY)
    INSERT INTO guarded_text VALUES ("AB")
    INSERT INTO guarded_text VALUES ("ABC")
    CREATE TABLE referencing_text (pid C(6) REFERENCES guarded_text)
    INSERT INTO referencing_text VALUES ("AB")
    SELECT guarded_text
    VAR textPath := (STRING)DbInfo(DBI_FULLPATH)
    VAR textParent := database:FindTable("guarded_text")
    VAR textRelation := database:FindTable("referencing_text"):Relations[0]
    textRelation:RIInfo := "IRI"
    USE IN guarded_text
    textParent:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_guarded_text()")
    textParent:Properties:Add(XSharp.RDD.DatabasePropertyType.DeleteTrigger, "custom_delete()")
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", textPath, "guarded_text", FALSE, FALSE))
    GO 1
    Xunit.Assert.True(RuntimeState.Workareas:CurrentWorkarea:Delete())
    RECALL
    USE IN guarded_text
    textParent:Properties:Add(XSharp.RDD.DatabasePropertyType.DeleteTrigger, "__ri_delete_guarded_text()")
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", textPath, "guarded_text", FALSE, FALSE))
    GO 2
    Xunit.Assert.True(RuntimeState.Workareas:CurrentWorkarea:Delete())
    GO 1
    Xunit.Assert.False(RuntimeState.Workareas:CurrentWorkarea:Delete())
    RuntimeState.LastRddError := NULL
    UPDATE guarded_text SET id = "ZZ" WHERE RECNO() = 1
    SELECT guarded_text
    GO 1
    Xunit.Assert.Equal("ZZ", ((STRING)FieldGet(1)):TrimEnd())
    RETURN

FUNCTION TestUpdateCascade() AS VOID
    VAR databasePath := System.IO.Path.Combine(SetDefault(), "update_cascade.dbc")
    Xunit.Assert.True(XSharp.RDD.Dbc.Create(databasePath))
    Xunit.Assert.True(XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE))
    XSharp.RDD.Dbc.Select("update_cascade")
    CREATE TABLE update_parent (id I PRIMARY KEY, label C(12))
    INSERT INTO update_parent VALUES (1, "one")
    INSERT INTO update_parent VALUES (2, "two")
    INSERT INTO update_parent VALUES (3, "three")
    CREATE TABLE update_child (id I PRIMARY KEY, pid I REFERENCES update_parent)
    INSERT INTO update_child VALUES (10, 1)
    INSERT INTO update_child VALUES (11, 1)
    INSERT INTO update_child VALUES (12, 2)

    VAR database := XSharp.RDD.DbcManager.ActiveDatabase
    VAR parent := database:FindTable("update_parent")
    VAR child := database:FindTable("update_child")
    child:Relations[0]:RIInfo := "CII"
    parent:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_update_parent()")
    VAR databaseDirectory := System.IO.Path.GetDirectoryName(databasePath)
    VAR parentPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, parent:Path))
    VAR childPath := System.IO.Path.Combine(System.IO.Path.GetDirectoryName(parentPath), child:Path)
    USE IN update_child
    USE IN update_parent
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", parentPath, "update_parent", FALSE, FALSE))
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", childPath, "update_child_existing", FALSE, FALSE))
    SELECT update_child_existing
    GO 3
    VAR childArea := (XSharp.RDD.DBFVFP)RuntimeState.Workareas:CurrentWorkarea
    SELECT update_parent

    UPDATE update_parent SET id = 5 WHERE id = 1
    Xunit.Assert.True(String.Equals("UPDATE_PARENT", Alias(), StringComparison.OrdinalIgnoreCase))
    Xunit.Assert.Equal(3u, childArea:RecNo)
    AssertNoRiCascadeWorkareas()
    childArea:GoTo(1)
    Xunit.Assert.Equal(5, (INT)childArea:GetValue(2))
    childArea:GoTo(2)
    Xunit.Assert.Equal(5, (INT)childArea:GetValue(2))
    childArea:GoTo(3)
    Xunit.Assert.Equal(2, (INT)childArea:GetValue(2))

    UPDATE update_parent SET label = "changed" WHERE id = 5
    childArea:GoTo(1)
    Xunit.Assert.True((INT)childArea:GetValue(2) == 5, "A non-key edit must not change child keys")
    SELECT update_parent
    GO 2
    VAR parentArea := (XSharp.RDD.DBFVFP)RuntimeState.Workareas:CurrentWorkarea
    Xunit.Assert.True(parentArea:PutValue(1, 6), "Direct RDD field updates must run the same cascade")
    childArea:GoTo(3)
    Xunit.Assert.Equal(6, (INT)childArea:GetValue(2))
    UPDATE update_parent SET id = 4 WHERE id = 3
    childArea:GoTo(3)
    Xunit.Assert.True((INT)childArea:GetValue(2) == 6, "A parent without children must update normally")

    CREATE TABLE update_text_parent (code C(4) PRIMARY KEY)
    INSERT INTO update_text_parent VALUES ("AB")
    CREATE TABLE update_text_child (pcode C(6) REFERENCES update_text_parent)
    INSERT INTO update_text_child VALUES ("AB")
    VAR textParent := database:FindTable("update_text_parent")
    VAR textChild := database:FindTable("update_text_child")
    textChild:Relations[0]:RIInfo := "CII"
    textParent:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_update_text_parent()")
    VAR textParentPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, textParent:Path))
    VAR textChildPath := System.IO.Path.Combine(System.IO.Path.GetDirectoryName(textParentPath), textChild:Path)
    USE IN update_text_child
    USE IN update_text_parent
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", textParentPath, "update_text_parent", FALSE, FALSE))
    UPDATE update_text_parent SET code = "CD" WHERE code = "AB"
    USE IN update_text_parent
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", textChildPath, "update_text_child_check", FALSE, FALSE))
    GO 1
    Xunit.Assert.Equal("CD", ((STRING)FieldGet(1)):TrimEnd())
    USE IN update_text_child_check

    CREATE TABLE update_chain_parent (id I PRIMARY KEY)
    INSERT INTO update_chain_parent VALUES (1)
    CREATE TABLE update_chain_child (parent_id I PRIMARY KEY REFERENCES update_chain_parent)
    INSERT INTO update_chain_child VALUES (1)
    CREATE TABLE update_chain_grandchild (child_id I REFERENCES update_chain_child)
    INSERT INTO update_chain_grandchild VALUES (1)
    VAR chainParent := database:FindTable("update_chain_parent")
    VAR chainChild := database:FindTable("update_chain_child")
    VAR chainGrandchild := database:FindTable("update_chain_grandchild")
    chainChild:Relations[0]:RIInfo := "CII"
    chainGrandchild:Relations[0]:RIInfo := "CII"
    chainParent:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_update_chain_parent()")
    chainChild:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_update_chain_child()")
    VAR chainParentPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, chainParent:Path))
    VAR chainChildPath := System.IO.Path.Combine(System.IO.Path.GetDirectoryName(chainParentPath), chainChild:Path)
    VAR chainGrandchildPath := System.IO.Path.Combine(System.IO.Path.GetDirectoryName(chainParentPath), chainGrandchild:Path)
    USE IN update_chain_grandchild
    USE IN update_chain_child
    USE IN update_chain_parent
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", chainParentPath, "update_chain_parent", FALSE, FALSE))
    UPDATE update_chain_parent SET id = 7 WHERE id = 1
    USE IN update_chain_parent
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", chainChildPath, "update_chain_child_check", FALSE, FALSE))
    GO 1
    Xunit.Assert.Equal(7, (INT)FieldGet(1))
    USE IN update_chain_child_check
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", chainGrandchildPath, "update_chain_grandchild_check", FALSE, FALSE))
    GO 1
    Xunit.Assert.Equal(7, (INT)FieldGet(1))
    USE IN update_chain_grandchild_check
    RETURN

FUNCTION TestUpdateCascadeRollback() AS VOID
    VAR databasePath := System.IO.Path.Combine(SetDefault(), "update_cascade_rollback.dbc")
    Xunit.Assert.True(XSharp.RDD.Dbc.Create(databasePath))
    Xunit.Assert.True(XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE))
    XSharp.RDD.Dbc.Select("update_cascade_rollback")
    CREATE TABLE update_rollback_parent (id I PRIMARY KEY, note M)
    INSERT INTO update_rollback_parent VALUES (1, "before one")
    INSERT INTO update_rollback_parent VALUES (2, "before two")
    CREATE TABLE update_rollback_good (id I PRIMARY KEY, pid I REFERENCES update_rollback_parent)
    INSERT INTO update_rollback_good VALUES (10, 1)
    INSERT INTO update_rollback_good VALUES (20, 2)
    CREATE TABLE update_rollback_bad (id I PRIMARY KEY, pid I REFERENCES update_rollback_parent, CHECK pid != 12)
    INSERT INTO update_rollback_bad VALUES (11, 1)
    INSERT INTO update_rollback_bad VALUES (21, 2)

    VAR database := XSharp.RDD.DbcManager.ActiveDatabase
    VAR parent := database:FindTable("update_rollback_parent")
    VAR goodChild := database:FindTable("update_rollback_good")
    VAR badChild := database:FindTable("update_rollback_bad")
    goodChild:Relations[0]:RIInfo := "CII"
    badChild:Relations[0]:RIInfo := "CII"
    parent:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_update_rollback_parent()")
    VAR databaseDirectory := System.IO.Path.GetDirectoryName(databasePath)
    VAR parentPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, parent:Path))
    VAR goodChildPath := System.IO.Path.Combine(System.IO.Path.GetDirectoryName(parentPath), goodChild:Path)
    VAR badChildPath := System.IO.Path.Combine(System.IO.Path.GetDirectoryName(parentPath), badChild:Path)
    USE IN update_rollback_bad
    USE IN update_rollback_good
    USE IN update_rollback_parent
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", parentPath, "update_rollback_parent", FALSE, FALSE))
    SELECT update_rollback_parent
    LOCAL rejected := FALSE AS LOGIC
    TRY
        UPDATE update_rollback_parent SET id = id + 10, note = "changed" WHERE id > 0
    CATCH
        rejected := TRUE
    END TRY
    Xunit.Assert.True(rejected, "A failing descendant update must reject its root row")
    GO 1
    Xunit.Assert.Equal(11, (INT)FieldGet(1))
    Xunit.Assert.Equal("changed", (STRING)FieldGet(2))
    GO 2
    Xunit.Assert.Equal(2, (INT)FieldGet(1))
    Xunit.Assert.Equal("before two", (STRING)FieldGet(2))
    Xunit.Assert.False(Used("update_rollback_good"))
    Xunit.Assert.False(Used("update_rollback_bad"))
    Xunit.Assert.False(System.IO.File.Exists(databasePath + ".xsharp-txn"))
    AssertNoRiCascadeWorkareas()

    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", goodChildPath, "update_rollback_good_check", FALSE, FALSE))
    GO 1
    Xunit.Assert.True((INT)FieldGet(2) == 11, "The earlier parent row and child update should remain committed")
    GO 2
    Xunit.Assert.True((INT)FieldGet(2) == 2, "The failing parent's child update should be rolled back")
    USE IN update_rollback_good_check
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", badChildPath, "update_rollback_bad_check", FALSE, FALSE))
    GO 1
    Xunit.Assert.Equal(11, (INT)FieldGet(2))
    GO 2
    Xunit.Assert.Equal(2, (INT)FieldGet(2))
    RETURN

FUNCTION TestUpdateCascadeExpressionKeys() AS VOID
    VAR databasePath := System.IO.Path.Combine(SetDefault(), "update_expression_cascade.dbc")
    Xunit.Assert.True(XSharp.RDD.Dbc.Create(databasePath))
    Xunit.Assert.True(XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE))
    XSharp.RDD.Dbc.Select("update_expression_cascade")

    CREATE TABLE ex_parent (id I PRIMARY KEY, code C(8) UNIQUE, amount N(10,3) UNIQUE, ;
        work_date D UNIQUE, stamp T UNIQUE, price Y UNIQUE, enabled L UNIQUE)
    INSERT INTO ex_parent VALUES (1, "ab", 2.5, DATE(), DATETIME(), 4.25, FALSE)
    INSERT INTO ex_parent VALUES (2, "cd", 3.5, DATE() + 30, DATETIME():AddDays(30), 5.25, TRUE)
    SELECT ex_parent
    CreateExpressionRiCandidateTag("code_expr", "UPPER(code)")
    CreateExpressionRiCandidateTag("amt_expr", "amount + 1")
    CreateExpressionRiCandidateTag("date_expr", "work_date + 1")
    CreateExpressionRiCandidateTag("stamp_expr", "stamp + 1")
    CreateExpressionRiCandidateTag("en_expr", "!enabled")
    GO 1
    VAR initialDateKey := FieldGet(4) + 1
    VAR initialStampKey := FieldGet(5) + 1

    CREATE TABLE ex_code (id I PRIMARY KEY, keyvalue C(8) UNIQUE REFERENCES ex_parent TAG code)
    INSERT INTO ex_code VALUES (1, "AB")
    CREATE TABLE ex_amount (id I PRIMARY KEY, keyvalue N(10,2) NULL REFERENCES ex_parent TAG amount)
    INSERT INTO ex_amount VALUES (1, 3.5)
    INSERT INTO ex_amount VALUES (2, NULL)
    CREATE TABLE ex_date (id I PRIMARY KEY, keyvalue D NULL REFERENCES ex_parent TAG work_date)
    INSERT INTO ex_date VALUES (1, initialDateKey)
    CREATE TABLE ex_stamp (id I PRIMARY KEY, keyvalue T NULL REFERENCES ex_parent TAG stamp)
    INSERT INTO ex_stamp VALUES (1, initialStampKey)
    CREATE TABLE ex_price (id I PRIMARY KEY, keyvalue Y NULL REFERENCES ex_parent TAG price)
    INSERT INTO ex_price VALUES (1, 4.25)
    CREATE TABLE ex_enabled (id I PRIMARY KEY, keyvalue L NULL REFERENCES ex_parent TAG enabled)
    INSERT INTO ex_enabled VALUES (1, TRUE)
    CREATE TABLE ex_grandchild (id I PRIMARY KEY, code C(8) REFERENCES ex_code TAG keyvalue, ;
        CHECK code != "BAD")
    INSERT INTO ex_grandchild VALUES (1, "AB")

    SELECT ex_amount
    INDEX ON keyvalue TAG ref_key
    SELECT ex_date
    INDEX ON keyvalue TAG ref_key
    SELECT ex_stamp
    INDEX ON keyvalue TAG ref_key
    SELECT ex_price
    INDEX ON keyvalue TAG ref_key
    SELECT ex_enabled
    INDEX ON keyvalue TAG ref_key
    SELECT ex_grandchild
    INDEX ON code TAG ref_key

    VAR database := XSharp.RDD.DbcManager.ActiveDatabase
    VAR parent := database:FindTable("ex_parent")
    VAR codeChild := database:FindTable("ex_code")
    VAR amountChild := database:FindTable("ex_amount")
    VAR dateChild := database:FindTable("ex_date")
    VAR stampChild := database:FindTable("ex_stamp")
    VAR priceChild := database:FindTable("ex_price")
    VAR enabledChild := database:FindTable("ex_enabled")
    VAR grandchild := database:FindTable("ex_grandchild")
    FOREACH VAR tagName IN <STRING>{"code_expr", "amt_expr", "date_expr", "stamp_expr", "en_expr"}
        MarkRiCandidateTag(parent, tagName)
    NEXT
    SetExpressionRiRelation(codeChild, "code_expr", "keyvalue", "CII")
    SetExpressionRiRelation(amountChild, "amt_expr", "ref_key", "CII")
    SetExpressionRiRelation(dateChild, "date_expr", "ref_key", "CII")
    SetExpressionRiRelation(stampChild, "stamp_expr", "ref_key", "CII")
    SetExpressionRiRelation(priceChild, "price", "ref_key", "CII")
    SetExpressionRiRelation(enabledChild, "en_expr", "ref_key", "CII")
    SetExpressionRiRelation(grandchild, "keyvalue", "ref_key", "CII")
    parent:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_ex_parent()")
    codeChild:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_ex_code()")

    VAR databaseDirectory := System.IO.Path.GetDirectoryName(databasePath)
    VAR parentPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, parent:Path))
    VAR codePath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, codeChild:Path))
    VAR amountPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, amountChild:Path))
    VAR datePath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, dateChild:Path))
    VAR stampPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, stampChild:Path))
    VAR pricePath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, priceChild:Path))
    VAR enabledPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, enabledChild:Path))
    VAR grandchildPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, grandchild:Path))
    SELECT ex_parent
    GO 1
    VAR originalDate := FieldGet(4)
    VAR originalStamp := FieldGet(5)
    VAR expectedDate := originalDate + 11
    VAR expectedStamp := originalStamp + 3

    USE IN ex_grandchild
    USE IN ex_enabled
    USE IN ex_price
    USE IN ex_stamp
    USE IN ex_date
    USE IN ex_amount
    USE IN ex_code
    USE IN ex_parent
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", codePath, "ex_code_existing", FALSE, FALSE))
    GO 1
    VAR codeArea := (XSharp.RDD.DBFVFP)RuntimeState.Workareas:CurrentWorkarea
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", parentPath, "ex_parent", FALSE, FALSE))

    UPDATE ex_parent SET code = "aB" WHERE id = 1
    Xunit.Assert.True(String.Equals("EX_PARENT", Alias(), StringComparison.OrdinalIgnoreCase))
    Xunit.Assert.Equal(1u, codeArea:RecNo)
    Xunit.Assert.Equal("AB", ((STRING)codeArea:GetValue(2)):TrimEnd())
    AssertNoRiCascadeWorkareas()

    GO 1
    VAR parentArea := (XSharp.RDD.DBFVFP)RuntimeState.Workareas:CurrentWorkarea
    Xunit.Assert.True(parentArea:PutValue(2, "xy"), "Direct RDD updates must cascade expression parent keys")
    Xunit.Assert.True(String.Equals("EX_PARENT", Alias(), StringComparison.OrdinalIgnoreCase))
    Xunit.Assert.Equal(1u, codeArea:RecNo)
    Xunit.Assert.Equal("XY", ((STRING)codeArea:GetValue(2)):TrimEnd())
    AssertNoRiCascadeWorkareas()
    USE IN ex_code_existing

    UPDATE ex_parent SET amount = 4.5, work_date = work_date + 10, stamp = stamp + 2, ;
        price = price + 2 WHERE id = 1
    AssertUpdateCascadeFieldValue(amountPath, 5.5)
    AssertUpdateCascadeFieldNull(amountPath, 2u)
    AssertUpdateCascadeFieldValue(datePath, expectedDate)
    AssertUpdateCascadeFieldValue(stampPath, expectedStamp)
    AssertUpdateCascadeFieldValue(pricePath, 6.25)
    AssertUpdateCascadeFieldValue(enabledPath, TRUE)
    AssertUpdateCascadeFieldValue(codePath, "XY")
    AssertUpdateCascadeFieldValue(grandchildPath, "XY")

    SELECT ex_parent
    GO 1
    LOCAL lossyAssignmentRejected := FALSE AS LOGIC
    TRY
        UPDATE ex_parent SET amount = 4.555 WHERE id = 1
    CATCH
        lossyAssignmentRejected := TRUE
    END TRY
    Xunit.Assert.True(lossyAssignmentRejected, "A child numeric field must reject a rounded cascade key")
    GO 1
    Xunit.Assert.True(ValueSame(4.5, FieldGet(3)), "A lossy cascade must restore the parent row")
    AssertUpdateCascadeFieldValue(amountPath, 5.5)
    AssertUpdateCascadeFieldNull(amountPath, 2u)

    SELECT ex_parent
    LOCAL descendantFailureRejected := FALSE AS LOGIC
    TRY
        UPDATE ex_parent SET code = "bad" WHERE id = 1
    CATCH
        descendantFailureRejected := TRUE
    END TRY
    Xunit.Assert.True(descendantFailureRejected, "A descendant CHECK failure must reject the expression-key update")
    SELECT ex_parent
    GO 1
    Xunit.Assert.Equal("xy", ((STRING)FieldGet(2)):TrimEnd())
    AssertUpdateCascadeFieldValue(codePath, "XY")
    AssertUpdateCascadeFieldValue(grandchildPath, "XY")
    Xunit.Assert.False(System.IO.File.Exists(databasePath + ".xsharp-txn"))
    AssertNoRiCascadeWorkareas()

    CREATE TABLE ex_self_parent (id I PRIMARY KEY)
    CREATE TABLE ex_self (id I PRIMARY KEY, parent_id I NULL REFERENCES ex_self_parent)
    INSERT INTO ex_self VALUES (1, NULL)
    INSERT INTO ex_self VALUES (2, 2)
    INSERT INTO ex_self VALUES (3, 3)
    SELECT ex_self
    INDEX ON parent_id TAG parent_id
    CreateExpressionRiCandidateTag("id_expr", "id + 1")
    VAR selfTable := database:FindTable("ex_self")
    MarkRiCandidateTag(selfTable, "id_expr")
    VAR selfRelation := selfTable:Relations[0]
    selfRelation:Properties:Add(XSharp.RDD.DatabasePropertyType.RelatedTable, selfTable:ObjectName)
    selfRelation:Properties:Add(XSharp.RDD.DatabasePropertyType.RelatedTag, "id_expr")
    selfRelation:Properties:Add(XSharp.RDD.DatabasePropertyType.RelatedChild, "parent_id")
    selfRelation:RIInfo := "CII"
    selfTable:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_ex_self()")
    VAR selfPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, selfTable:Path))
    USE IN ex_self
    USE IN ex_self_parent
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", selfPath, "ex_self", FALSE, FALSE))
    UPDATE ex_self SET id = 10 WHERE id = 1
    GO 2
    Xunit.Assert.True((INT)FieldGet(2) == 11, "Expression self-cascades must update a direct child key")
    GO 3
    Xunit.Assert.Equal(3, (INT)FieldGet(2))
    AssertNoRiCascadeWorkareas()

    CREATE TABLE ex_logic_parent (id I PRIMARY KEY, enabled L UNIQUE)
    INSERT INTO ex_logic_parent VALUES (1, FALSE)
    SELECT ex_logic_parent
    CreateExpressionRiCandidateTag("en_expr", "!enabled")
    CREATE TABLE ex_logic_child (id I PRIMARY KEY, keyvalue L NULL REFERENCES ex_logic_parent TAG enabled)
    INSERT INTO ex_logic_child VALUES (1, TRUE)
    SELECT ex_logic_child
    INDEX ON keyvalue TAG ref_key
    VAR logicParent := database:FindTable("ex_logic_parent")
    VAR logicChild := database:FindTable("ex_logic_child")
    MarkRiCandidateTag(logicParent, "en_expr")
    SetExpressionRiRelation(logicChild, "en_expr", "ref_key", "CII")
    logicParent:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_ex_logic_parent()")
    VAR logicParentPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, logicParent:Path))
    VAR logicChildPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, logicChild:Path))
    USE IN ex_logic_child
    USE IN ex_logic_parent
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", logicParentPath, "ex_logic_parent", FALSE, FALSE))
    UPDATE ex_logic_parent SET enabled = TRUE WHERE id = 1
    AssertUpdateCascadeFieldValue(logicChildPath, FALSE)
    AssertNoRiCascadeWorkareas()
    RETURN

FUNCTION AssertUpdateCascadeFieldValue(path AS STRING, expected AS OBJECT) AS VOID
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", path, "ri_update_value_check", FALSE, FALSE))
    GO 1
    VAR actual := FieldGet(2)
    Xunit.Assert.True(ValueSame(expected, actual), "Cascade field value mismatch. Expected " + ;
        IIF(expected == NULL, "<NULL>", expected:ToString()) + ", got " + ;
        IIF(actual == NULL, "<NULL>", actual:ToString()))
    DbCloseArea()
    RETURN

FUNCTION AssertUpdateCascadeFieldNull(path AS STRING, recordNumber AS DWORD) AS VOID
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", path, "ri_update_null_check", FALSE, FALSE))
    GO recordNumber
    VAR actual := FieldGet(2)
    Xunit.Assert.True(IsNull(actual), "An unrelated nullable key must remain NULL")
    DbCloseArea()
    RETURN

FUNCTION TestDeleteCascade() AS VOID
    VAR databasePath := System.IO.Path.Combine(SetDefault(), "delete_cascade.dbc")
    Xunit.Assert.True(XSharp.RDD.Dbc.Create(databasePath))
    Xunit.Assert.True(XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE))
    XSharp.RDD.Dbc.Select("delete_cascade")
    CREATE TABLE cascade_parent (id I PRIMARY KEY)
    INSERT INTO cascade_parent VALUES (1)
    INSERT INTO cascade_parent VALUES (2)
    INSERT INTO cascade_parent VALUES (3)
    CREATE TABLE cascade_child (id I PRIMARY KEY, pid I REFERENCES cascade_parent)
    INSERT INTO cascade_child VALUES (10, 1)
    INSERT INTO cascade_child VALUES (11, 1)
    INSERT INTO cascade_child VALUES (12, 2)
    INSERT INTO cascade_child VALUES (13, 2)
    DELETE FROM cascade_child WHERE RECNO() = 4
    CREATE TABLE cascade_grandchild (id I PRIMARY KEY, child_id I REFERENCES cascade_child)
    INSERT INTO cascade_grandchild VALUES (100, 10)
    INSERT INTO cascade_grandchild VALUES (101, 11)
    INSERT INTO cascade_grandchild VALUES (102, 12)

    VAR database := XSharp.RDD.DbcManager.ActiveDatabase
    VAR parent := database:FindTable("cascade_parent")
    VAR child := database:FindTable("cascade_child")
    VAR grandchild := database:FindTable("cascade_grandchild")
    child:Relations[0]:RIInfo := "ICI"
    grandchild:Relations[0]:RIInfo := "ICI"
    parent:Properties:Add(XSharp.RDD.DatabasePropertyType.DeleteTrigger, "__ri_delete_cascade_parent()")
    child:Properties:Add(XSharp.RDD.DatabasePropertyType.DeleteTrigger, "__ri_delete_cascade_child()")
    VAR databaseDirectory := System.IO.Path.GetDirectoryName(databasePath)
    VAR parentPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, parent:Path))
    VAR childPath := System.IO.Path.Combine(System.IO.Path.GetDirectoryName(parentPath), child:Path)
    VAR grandchildPath := System.IO.Path.Combine(System.IO.Path.GetDirectoryName(parentPath), grandchild:Path)
    USE IN cascade_grandchild
    USE IN cascade_child
    USE IN cascade_parent

    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", parentPath, "cascade_parent", FALSE, FALSE))
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", childPath, "cascade_child_existing", FALSE, FALSE))
    SELECT cascade_child_existing
    GO 3
    VAR childArea := (XSharp.RDD.DBFVFP)RuntimeState.Workareas:CurrentWorkarea
    SELECT cascade_parent
    DELETE FROM cascade_parent WHERE id = 1
    Xunit.Assert.Equal(3u, childArea:RecNo)
    Xunit.Assert.Equal("CASCADE_PARENT", Alias(), StringComparer.OrdinalIgnoreCase)
    Xunit.Assert.False(Used("cascade_grandchild"))
    AssertNoRiCascadeWorkareas()

    SELECT cascade_child_existing
    GO 1
    Xunit.Assert.True(Deleted())
    GO 2
    Xunit.Assert.True(Deleted())
    GO 3
    Xunit.Assert.False(Deleted())
    GO 4
    Xunit.Assert.True(Deleted())
    SELECT cascade_parent
    GO 1
    Xunit.Assert.True(Deleted())
    DELETE FROM cascade_parent WHERE id = 3
    GO 3
    Xunit.Assert.True(Deleted(), "A parent with no children should still be deleted")
    DELETE FROM cascade_parent WHERE id = 2
    SELECT cascade_child_existing
    GO 3
    Xunit.Assert.True(Deleted())

    USE IN cascade_child_existing
    USE IN cascade_parent
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", childPath, "cascade_child_reopened", FALSE, FALSE))
    Xunit.Assert.True(DbSetOrder("id"))
    Xunit.Assert.True(DbSeek(10))
    Xunit.Assert.True(Deleted())
    Xunit.Assert.True(DbSeek(12))
    Xunit.Assert.True(Deleted())
    Xunit.Assert.True(DbSeek(13))
    Xunit.Assert.True(Deleted())
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", grandchildPath, "cascade_grandchild_reopened", FALSE, FALSE))
    Xunit.Assert.True(DbSetOrder("id"))
    Xunit.Assert.True(DbSeek(100))
    Xunit.Assert.True(Deleted())
    Xunit.Assert.True(DbSeek(101))
    Xunit.Assert.True(Deleted())
    Xunit.Assert.True(DbSeek(102))
    Xunit.Assert.True(Deleted())
    USE IN cascade_child_reopened
    USE IN cascade_grandchild_reopened

    CREATE TABLE cascade_text_parent (code C(4) PRIMARY KEY)
    INSERT INTO cascade_text_parent VALUES ("AB")
    CREATE TABLE cascade_text_child (pcode C(6) REFERENCES cascade_text_parent)
    INSERT INTO cascade_text_child VALUES ("AB")
    VAR textParent := database:FindTable("cascade_text_parent")
    VAR textChild := database:FindTable("cascade_text_child")
    textChild:Relations[0]:RIInfo := "ICI"
    textParent:Properties:Add(XSharp.RDD.DatabasePropertyType.DeleteTrigger, "__ri_delete_cascade_text_parent()")
    VAR textParentPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, textParent:Path))
    VAR textChildPath := System.IO.Path.Combine(System.IO.Path.GetDirectoryName(textParentPath), textChild:Path)
    USE IN cascade_text_child
    USE IN cascade_text_parent
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", textParentPath, "cascade_text_parent", FALSE, FALSE))
    DELETE FROM cascade_text_parent WHERE code = "AB"
    USE IN cascade_text_parent
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", textChildPath, "cascade_text_child", FALSE, FALSE))
    GO 1
    Xunit.Assert.True(Deleted())
    RETURN

FUNCTION TestDeleteCascadeRollback() AS VOID
    VAR databasePath := System.IO.Path.Combine(SetDefault(), "delete_cascade_rollback.dbc")
    Xunit.Assert.True(XSharp.RDD.Dbc.Create(databasePath))
    Xunit.Assert.True(XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE))
    XSharp.RDD.Dbc.Select("delete_cascade_rollback")
    CREATE TABLE rollback_parent (id I PRIMARY KEY)
    INSERT INTO rollback_parent VALUES (1)
    INSERT INTO rollback_parent VALUES (2)
    CREATE TABLE rollback_child (id I PRIMARY KEY, pid I REFERENCES rollback_parent)
    INSERT INTO rollback_child VALUES (10, 1)
    INSERT INTO rollback_child VALUES (20, 2)
    INSERT INTO rollback_child VALUES (21, 2)
    CREATE TABLE rollback_grandchild (child_id I REFERENCES rollback_child)
    INSERT INTO rollback_grandchild VALUES (21)

    VAR database := XSharp.RDD.DbcManager.ActiveDatabase
    VAR parent := database:FindTable("rollback_parent")
    VAR child := database:FindTable("rollback_child")
    VAR grandchild := database:FindTable("rollback_grandchild")
    child:Relations[0]:RIInfo := "ICI"
    grandchild:Relations[0]:RIInfo := "IRI"
    parent:Properties:Add(XSharp.RDD.DatabasePropertyType.DeleteTrigger, "__ri_delete_rollback_parent()")
    child:Properties:Add(XSharp.RDD.DatabasePropertyType.DeleteTrigger, "__ri_delete_rollback_child()")
    VAR databaseDirectory := System.IO.Path.GetDirectoryName(databasePath)
    VAR parentPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, parent:Path))
    VAR childPath := System.IO.Path.Combine(System.IO.Path.GetDirectoryName(parentPath), child:Path)
    USE IN rollback_grandchild
    USE IN rollback_child
    USE IN rollback_parent
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", parentPath, "rollback_parent", FALSE, FALSE))

    LOCAL rejected := FALSE AS LOGIC
    TRY
        DELETE FROM rollback_parent WHERE id > 0
    CATCH ex AS Error
        rejected := TRUE
        Xunit.Assert.Contains("Delete restrict", ex:Message)
    END TRY
    Xunit.Assert.True(rejected, "Expected the grandchild Restrict rule to fail the cascade")
    Xunit.Assert.Equal("ROLLBACK_PARENT", Alias(), StringComparer.OrdinalIgnoreCase)
    SELECT rollback_parent
    GO 1
    Xunit.Assert.True(Deleted(), "The earlier parent row should stay committed")
    GO 2
    Xunit.Assert.False(Deleted(), "The failing parent row should be restored")
    Xunit.Assert.False(Used("rollback_child"))
    Xunit.Assert.False(Used("rollback_grandchild"))
    Xunit.Assert.False(System.IO.File.Exists(databasePath + ".xsharp-txn"))
    AssertNoRiCascadeWorkareas()

    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", childPath, "rollback_child_check", FALSE, FALSE))
    Xunit.Assert.True(DbSetOrder("id"))
    Xunit.Assert.True(DbSeek(10))
    Xunit.Assert.True(Deleted(), "The successful earlier cascade should stay committed")
    Xunit.Assert.True(DbSeek(20))
    Xunit.Assert.False(Deleted())
    Xunit.Assert.True(DbSeek(21))
    Xunit.Assert.False(Deleted())
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", System.IO.Path.Combine(databaseDirectory, grandchild:Path), ;
        "rollback_grandchild_check", FALSE, FALSE))
    GO 1
    Xunit.Assert.False(Deleted())
    RETURN

FUNCTION TestSelfReferentialRi() AS VOID
    VAR databasePath := System.IO.Path.Combine(SetDefault(), "self_ri.dbc")
    Xunit.Assert.True(XSharp.RDD.Dbc.Create(databasePath))
    Xunit.Assert.True(XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE))
    XSharp.RDD.Dbc.Select("self_ri")
    CREATE TABLE self_ri_parent (id I PRIMARY KEY)

    CREATE TABLE self_insert (id I PRIMARY KEY, parent_id I NULL REFERENCES self_ri_parent)
    INSERT INTO self_insert VALUES (1, NULL)
    INSERT INTO self_insert VALUES (8, NULL)
    DELETE FROM self_insert WHERE id = 8
    VAR database := XSharp.RDD.DbcManager.ActiveDatabase
    VAR insertTable := database:FindTable("self_insert")
    SetSelfRelation(insertTable, "IIR")
    insertTable:Properties:Add(XSharp.RDD.DatabasePropertyType.InsertTrigger, "__ri_insert_self_insert()")
    insertTable:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_self_insert()")
    VAR databaseDirectory := System.IO.Path.GetDirectoryName(databasePath)
    VAR insertPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, insertTable:Path))
    USE IN self_insert
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", insertPath, "self_insert", FALSE, FALSE))
    INSERT INTO self_insert VALUES (2, 1)
    FOREACH VAR invalidParent IN <INT>{8, 99}
        LOCAL rejected := FALSE AS LOGIC
        TRY
            INSERT INTO self_insert VALUES (invalidParent + 10, invalidParent)
        CATCH AS Error
            rejected := TRUE
        END TRY
        Xunit.Assert.True(rejected, "Self-referential Restrict Insert should reject a missing or deleted parent")
    NEXT
    LOCAL nullRejected := FALSE AS LOGIC
    TRY
        INSERT INTO self_insert VALUES (30, NULL)
    CATCH AS Error
        nullRejected := TRUE
    END TRY
    Xunit.Assert.True(nullRejected, "Self-referential Restrict Insert should preserve NULL-key behavior")
    Xunit.Assert.Equal("SELF_INSERT", Alias(), StringComparer.OrdinalIgnoreCase)
    AssertNoRiCascadeWorkareas()
    USE IN self_insert

    CREATE TABLE self_restrict (id I PRIMARY KEY, parent_id I NULL REFERENCES self_ri_parent)
    INSERT INTO self_restrict VALUES (1, NULL)
    INSERT INTO self_restrict VALUES (2, 1)
    INSERT INTO self_restrict VALUES (3, 2)
    INSERT INTO self_restrict VALUES (4, NULL)
    INSERT INTO self_restrict VALUES (5, 4)
    DELETE FROM self_restrict WHERE id = 5
    VAR restrictTable := database:FindTable("self_restrict")
    SetSelfRelation(restrictTable, "RRI")
    restrictTable:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_self_restrict()")
    restrictTable:Properties:Add(XSharp.RDD.DatabasePropertyType.DeleteTrigger, "__ri_delete_self_restrict()")
    VAR restrictPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, restrictTable:Path))
    USE IN self_restrict
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", restrictPath, "self_restrict", FALSE, FALSE))
    SELECT self_restrict
    LOCAL rejectedUpdate := FALSE AS LOGIC
    TRY
        UPDATE self_restrict SET id = 9 WHERE id = 1
    CATCH AS Error
        rejectedUpdate := TRUE
    END TRY
    Xunit.Assert.True(rejectedUpdate, "A referenced self key update should be restricted")
    LOCAL rejectedDelete := FALSE AS LOGIC
    TRY
        DELETE FROM self_restrict WHERE id = 1
    CATCH AS Error
        rejectedDelete := TRUE
    END TRY
    Xunit.Assert.True(rejectedDelete, "A self key with live children should be restricted")
    Xunit.Assert.True(DbSetOrder("id"))
    Xunit.Assert.True(DbSeek(1))
    VAR restrictArea := (XSharp.RDD.DBFVFP)RuntimeState.Workareas:CurrentWorkarea
    RuntimeState.LastRddError := NULL
    Xunit.Assert.False(restrictArea:PutValue(1, 9), "Direct RDD updates should enforce self Restrict Update")
    RuntimeState.LastRddError := NULL
    Xunit.Assert.False(restrictArea:Delete(), "Direct RDD deletes should enforce self Restrict Delete")
    RuntimeState.LastRddError := NULL
    UPDATE self_restrict SET id = 40 WHERE id = 4
    DELETE FROM self_restrict WHERE id = 40
    Xunit.Assert.True(DbSeek(1))
    Xunit.Assert.Equal(1, (INT)FieldGet(1))
    Xunit.Assert.False(Deleted())
    AssertNoRiCascadeWorkareas()
    USE IN self_restrict

    CREATE TABLE self_update (id I PRIMARY KEY, parent_id I NULL REFERENCES self_ri_parent, note M)
    INSERT INTO self_update VALUES (1, NULL, "root")
    INSERT INTO self_update VALUES (2, 1, "child")
    INSERT INTO self_update VALUES (3, 2, "grandchild")
    INSERT INTO self_update VALUES (4, 1, "sibling")
    INSERT INTO self_update VALUES (6, 6, "self")
    VAR updateTable := database:FindTable("self_update")
    SetSelfRelation(updateTable, "CII")
    updateTable:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_self_update()")
    VAR updatePath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, updateTable:Path))
    USE IN self_update
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", updatePath, "self_update", FALSE, FALSE))
    SELECT self_update
    GO 4
    VAR updateArea := (XSharp.RDD.DBFVFP)RuntimeState.Workareas:CurrentWorkarea
    VAR previousWorkarea := RuntimeState.Workareas:CurrentWorkareaNO
    UPDATE self_update SET id = 10, note = "root changed" WHERE id = 1
    Xunit.Assert.Equal(previousWorkarea, RuntimeState.Workareas:CurrentWorkareaNO)
    Xunit.Assert.True(Object.ReferenceEquals(updateArea, RuntimeState.Workareas:CurrentWorkarea))
    GO 1
    Xunit.Assert.Equal(10, (INT)FieldGet(1))
    Xunit.Assert.Equal("root changed", ((STRING)FieldGet(3)):TrimEnd())
    GO 2
    Xunit.Assert.Equal(10, (INT)FieldGet(2))
    GO 3
    Xunit.Assert.Equal(2, (INT)FieldGet(2))
    GO 4
    Xunit.Assert.Equal(10, (INT)FieldGet(2))
    GO 5
    Xunit.Assert.Equal(6, (INT)FieldGet(1))
    VAR selfRecord := updateArea:RecNo
    VAR selfUpdateArea := RuntimeState.Workareas:CurrentWorkarea
    Xunit.Assert.True(selfUpdateArea:PutValue(1, 60), "Direct RDD updates should cascade self references")
    Xunit.Assert.Equal(selfRecord, updateArea:RecNo)
    Xunit.Assert.Equal(60, (INT)FieldGet(2))
    GO 2
    VAR directUpdateArea := RuntimeState.Workareas:CurrentWorkarea
    Xunit.Assert.True(directUpdateArea:PutValue(1, 20), "Direct RDD parent updates should cascade to self children")
    GO 3
    Xunit.Assert.Equal(20, (INT)FieldGet(2))
    AssertNoRiCascadeWorkareas()
    USE IN self_update

    CREATE TABLE self_update_fail (id I PRIMARY KEY, parent_id I NULL REFERENCES self_ri_parent, note M, CHECK parent_id != 9)
    INSERT INTO self_update_fail VALUES (1, NULL, "before")
    INSERT INTO self_update_fail VALUES (2, 1, "child")
    INSERT INTO self_update_fail VALUES (3, 1, "sibling")
    VAR failUpdateTable := database:FindTable("self_update_fail")
    SetSelfRelation(failUpdateTable, "CII")
    failUpdateTable:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_self_update_fail()")
    VAR failUpdatePath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, failUpdateTable:Path))
    USE IN self_update_fail
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", failUpdatePath, "self_update_fail", FALSE, FALSE))
    LOCAL cascadeUpdateRejected := FALSE AS LOGIC
    TRY
        UPDATE self_update_fail SET id = 9, note = "changed" WHERE id = 1
    CATCH AS Error
        cascadeUpdateRejected := TRUE
    END TRY
    Xunit.Assert.True(cascadeUpdateRejected, "A self cascade failing a child CHECK should reject the root update")
    GO 1
    Xunit.Assert.Equal(1, (INT)FieldGet(1))
    Xunit.Assert.Equal("before", ((STRING)FieldGet(3)):TrimEnd())
    GO 2
    Xunit.Assert.Equal(1, (INT)FieldGet(2))
    GO 3
    Xunit.Assert.Equal(1, (INT)FieldGet(2))
    Xunit.Assert.False(System.IO.File.Exists(databasePath + ".xsharp-txn"))
    AssertNoRiCascadeWorkareas()
    USE IN self_update_fail

    CREATE TABLE self_char_parent (code C(4) PRIMARY KEY)
    CREATE TABLE self_char (code C(4) PRIMARY KEY, parent C(6) NULL REFERENCES self_char_parent TAG code)
    INSERT INTO self_char VALUES ("AB", NULL)
    INSERT INTO self_char VALUES ("CD", "AB")
    INSERT INTO self_char VALUES ("EF", "CD")
    INSERT INTO self_char VALUES ("GH", "GH")
    VAR charTable := database:FindTable("self_char")
    SetSelfRelation(charTable, "CII", "code")
    charTable:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_self_char()")
    VAR charPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, charTable:Path))
    USE IN self_char
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", charPath, "self_char", FALSE, FALSE))
    UPDATE self_char SET code = "XY" WHERE code = "AB"
    GO 1
    Xunit.Assert.Equal("XY", ((STRING)FieldGet(1)):TrimEnd())
    GO 2
    Xunit.Assert.Equal("XY", ((STRING)FieldGet(2)):TrimEnd())
    GO 3
    Xunit.Assert.Equal("CD", ((STRING)FieldGet(2)):TrimEnd())
    UPDATE self_char SET code = "QR" WHERE code = "GH"
    GO 4
    Xunit.Assert.Equal("QR", ((STRING)FieldGet(1)):TrimEnd())
    Xunit.Assert.Equal("QR", ((STRING)FieldGet(2)):TrimEnd())
    AssertNoRiCascadeWorkareas()
    USE IN self_char

    CREATE TABLE self_delete (id I PRIMARY KEY, parent_id I NULL REFERENCES self_ri_parent)
    INSERT INTO self_delete VALUES (1, NULL)
    INSERT INTO self_delete VALUES (2, 1)
    INSERT INTO self_delete VALUES (3, 2)
    INSERT INTO self_delete VALUES (4, 1)
    INSERT INTO self_delete VALUES (10, 11)
    INSERT INTO self_delete VALUES (11, 10)
    INSERT INTO self_delete VALUES (20, 20)
    VAR deleteTable := database:FindTable("self_delete")
    SetSelfRelation(deleteTable, "ICI")
    deleteTable:Properties:Add(XSharp.RDD.DatabasePropertyType.DeleteTrigger, "__ri_delete_self_delete()")
    VAR deletePath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, deleteTable:Path))
    USE IN self_delete
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", deletePath, "self_delete", FALSE, FALSE))
    SELECT self_delete
    GO 7
    VAR deleteArea := (XSharp.RDD.DBFVFP)RuntimeState.Workareas:CurrentWorkarea
    DELETE FROM self_delete WHERE id = 1
    Xunit.Assert.Equal("SELF_DELETE", Alias(), StringComparer.OrdinalIgnoreCase)
    Xunit.Assert.True(Object.ReferenceEquals(deleteArea, RuntimeState.Workareas:CurrentWorkarea))
    FOR LOCAL recordNumber := 1 AS DWORD TO 4u
        GO recordNumber
        Xunit.Assert.True(Deleted(), "A descendant of a deleted self parent should be deleted")
    NEXT
    DELETE FROM self_delete WHERE id = 10
    GO 5
    Xunit.Assert.True(Deleted(), "A self cascade should terminate and delete a two-row cycle")
    GO 6
    Xunit.Assert.True(Deleted())
    Xunit.Assert.True(DbSeek(20))
    VAR deleteRecord := deleteArea:RecNo
    Xunit.Assert.True(deleteArea:Delete(), "Direct RDD self-delete should cascade")
    Xunit.Assert.Equal(deleteRecord, deleteArea:RecNo)
    GO 7
    Xunit.Assert.True(Deleted(), "A self cascade should delete a self-referencing row once")
    AssertNoRiCascadeWorkareas()
    USE IN self_delete

    CREATE TABLE self_delete_rollback (id I PRIMARY KEY, cpid I NULL REFERENCES self_ri_parent, ;
        rpid I NULL REFERENCES self_ri_parent)
    INSERT INTO self_delete_rollback VALUES (1, NULL, NULL)
    INSERT INTO self_delete_rollback VALUES (2, 1, NULL)
    INSERT INTO self_delete_rollback VALUES (3, 1, NULL)
    INSERT INTO self_delete_rollback VALUES (4, 3, 3)
    VAR rollbackTable := database:FindTable("self_delete_rollback")
    FOREACH VAR relation IN rollbackTable:Relations
        relation:Properties:Add(XSharp.RDD.DatabasePropertyType.RelatedTable, rollbackTable:ObjectName)
        relation:Properties:Add(XSharp.RDD.DatabasePropertyType.RelatedTag, "id")
        IF String.Equals(relation:ChildTag, "cpid", StringComparison.OrdinalIgnoreCase)
            relation:RIInfo := "ICI"
        ELSEIF String.Equals(relation:ChildTag, "rpid", StringComparison.OrdinalIgnoreCase)
            relation:RIInfo := "IRI"
        ENDIF
    NEXT
    rollbackTable:Properties:Add(XSharp.RDD.DatabasePropertyType.DeleteTrigger, "__ri_delete_self_delete_rollback()")
    VAR rollbackPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, rollbackTable:Path))
    USE IN self_delete_rollback
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", rollbackPath, "self_delete_rollback", FALSE, FALSE))
    LOCAL cascadeDeleteRejected := FALSE AS LOGIC
    TRY
        DELETE FROM self_delete_rollback WHERE id = 1
    CATCH AS Error
        cascadeDeleteRejected := TRUE
    END TRY
    Xunit.Assert.True(cascadeDeleteRejected, "A descendant Restrict rule should fail the self cascade")
    FOR LOCAL recordNumber := 1 AS DWORD TO 4u
        GO recordNumber
        Xunit.Assert.False(Deleted(), "A failed self cascade should roll back earlier descendant deletes")
    NEXT
    Xunit.Assert.False(System.IO.File.Exists(databasePath + ".xsharp-txn"))
    AssertNoRiCascadeWorkareas()
    USE IN self_delete_rollback

    CREATE TABLE self_deep (id I PRIMARY KEY, parent_id I NULL REFERENCES self_ri_parent)
    INSERT INTO self_deep VALUES (1, NULL)
    FOR LOCAL key := 2 AS INT TO 1200
        INSERT INTO self_deep VALUES (key, key - 1)
    NEXT
    VAR deepTable := database:FindTable("self_deep")
    SetSelfRelation(deepTable, "ICI")
    deepTable:Properties:Add(XSharp.RDD.DatabasePropertyType.DeleteTrigger, "__ri_delete_self_deep()")
    VAR deepPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, deepTable:Path))
    USE IN self_deep
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", deepPath, "self_deep", FALSE, FALSE))
    DELETE FROM self_deep WHERE id = 1
    LOCAL liveRecords := 0 AS INT
    FOR LOCAL recordNumber := 1 AS DWORD TO 1200u
        GO recordNumber
        IF !Deleted()
            liveRecords++
        ENDIF
    NEXT
    Xunit.Assert.Equal(0, liveRecords)
    AssertNoRiCascadeWorkareas()
    RETURN

FUNCTION TestExpressionKeyRi() AS VOID
    VAR databasePath := System.IO.Path.Combine(SetDefault(), "expression_ri.dbc")
    Xunit.Assert.True(XSharp.RDD.Dbc.Create(databasePath))
    Xunit.Assert.True(XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE))
    XSharp.RDD.Dbc.Select("expression_ri")
    CREATE TABLE expression_parent (id I PRIMARY KEY, code C(8) UNIQUE, amount N(10,2) UNIQUE, ;
        work_date D UNIQUE, stamp T UNIQUE, price Y UNIQUE, enabled L UNIQUE)
    INSERT INTO expression_parent VALUES (1, "ab", 2.5, DATE(), DATETIME(), 4.25, FALSE)
    INSERT INTO expression_parent VALUES (2, "cd", 3.5, DATE() + 1, DATETIME():AddDays(1), 5.25, TRUE)
    CreateExpressionRiCandidateTag("code_expr", "UPPER(code)")
    CreateExpressionRiCandidateTag("amt_expr", "amount + 1")
    CreateExpressionRiCandidateTag("date_expr", "work_date + 1")
    CreateExpressionRiCandidateTag("en_expr", "!enabled")

    CREATE TABLE expression_child_code (id I PRIMARY KEY, keyvalue C(8) NULL REFERENCES expression_parent TAG code)
    CREATE TABLE expression_child_amount (id I PRIMARY KEY, keyvalue N(10,2) NULL REFERENCES expression_parent TAG amount)
    CREATE TABLE expression_child_date (id I PRIMARY KEY, keyvalue D NULL REFERENCES expression_parent TAG work_date)
    CREATE TABLE expression_child_stamp (id I PRIMARY KEY, keyvalue T NULL REFERENCES expression_parent TAG stamp)
    CREATE TABLE expression_child_price (id I PRIMARY KEY, keyvalue Y NULL REFERENCES expression_parent TAG price)
    CREATE TABLE expression_child_enabled (id I PRIMARY KEY, keyvalue L NULL REFERENCES expression_parent TAG enabled)
    INSERT INTO expression_child_code (id, keyvalue) SELECT 1, code FROM expression_parent WHERE id = 1
    INSERT INTO expression_child_amount (id, keyvalue) SELECT 1, amount FROM expression_parent WHERE id = 1
    INSERT INTO expression_child_date (id, keyvalue) SELECT 1, work_date FROM expression_parent WHERE id = 1
    INSERT INTO expression_child_stamp (id, keyvalue) SELECT 1, stamp FROM expression_parent WHERE id = 1
    INSERT INTO expression_child_price (id, keyvalue) SELECT 1, price FROM expression_parent WHERE id = 1
    INSERT INTO expression_child_enabled (id, keyvalue) SELECT 1, enabled FROM expression_parent WHERE id = 1

    SELECT expression_child_code
    INDEX ON UPPER(keyvalue) TAG ref_expr
    SELECT expression_child_amount
    INDEX ON keyvalue + 1 TAG ref_expr
    SELECT expression_child_date
    INDEX ON keyvalue + 1 TAG ref_expr
    SELECT expression_child_stamp
    SELECT expression_child_enabled
    INDEX ON !keyvalue TAG ref_expr

    VAR database := XSharp.RDD.DbcManager.ActiveDatabase
    VAR parent := database:FindTable("expression_parent")
    VAR codeChild := database:FindTable("expression_child_code")
    VAR amountChild := database:FindTable("expression_child_amount")
    VAR dateChild := database:FindTable("expression_child_date")
    VAR stampChild := database:FindTable("expression_child_stamp")
    VAR priceChild := database:FindTable("expression_child_price")
    VAR enabledChild := database:FindTable("expression_child_enabled")
    MarkRiCandidateTag(parent, "code_expr")
    MarkRiCandidateTag(parent, "amt_expr")
    MarkRiCandidateTag(parent, "date_expr")
    MarkRiCandidateTag(parent, "en_expr")
    SetExpressionRiRelation(codeChild, "code_expr", "ref_expr", "RRR")
    SetExpressionRiRelation(amountChild, "amt_expr", "ref_expr", "IIR")
    SetExpressionRiRelation(dateChild, "date_expr", "ref_expr", "IIR")
    SetExpressionRiRelation(stampChild, "stamp", "keyvalue", "IIR")
    SetExpressionRiRelation(priceChild, "price", "keyvalue", "IIR")
    SetExpressionRiRelation(enabledChild, "en_expr", "ref_expr", "IIR")
    parent:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_expression_parent()")
    parent:Properties:Add(XSharp.RDD.DatabasePropertyType.DeleteTrigger, "__ri_delete_expression_parent()")
    FOREACH VAR child IN <XSharp.RDD.DbcTable>{codeChild, amountChild, dateChild, stampChild, priceChild, enabledChild}
        child:Properties:Add(XSharp.RDD.DatabasePropertyType.InsertTrigger, "__ri_insert_" + child:ObjectName + "()")
        child:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_" + child:ObjectName + "()")
    NEXT

    VAR databaseDirectory := System.IO.Path.GetDirectoryName(databasePath)
    VAR parentPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, parent:Path))
    VAR codePath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, codeChild:Path))
    VAR amountPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, amountChild:Path))
    VAR datePath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, dateChild:Path))
    VAR stampPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, stampChild:Path))
    VAR pricePath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, priceChild:Path))
    VAR enabledPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, enabledChild:Path))
    DELETE FROM expression_parent WHERE id = 2
    USE IN expression_child_code
    USE IN expression_child_amount
    USE IN expression_child_date
    USE IN expression_child_stamp
    USE IN expression_child_price
    USE IN expression_child_enabled
    USE IN expression_parent

    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", codePath, "expression_child_code", FALSE, FALSE))
    INSERT INTO expression_child_code VALUES (2, "aB")
    INSERT INTO expression_child_code (id, keyvalue) SELECT 3, code FROM expression_parent WHERE id = 1
    LOCAL codeMissingRejected := FALSE AS LOGIC
    TRY
        INSERT INTO expression_child_code VALUES (4, "ZZ")
    CATCH ex AS Error
        codeMissingRejected := TRUE
        Xunit.Assert.Equal(1539u, ex:SubCode)
    END TRY
    Xunit.Assert.True(codeMissingRejected, "A missing expression key parent should be rejected")
    LOCAL codeDeletedRejected := FALSE AS LOGIC
    TRY
        INSERT INTO expression_child_code VALUES (5, "cd")
    CATCH ex AS Error
        codeDeletedRejected := TRUE
        Xunit.Assert.Equal(1539u, ex:SubCode)
    END TRY
    Xunit.Assert.True(codeDeletedRejected, "A deleted expression key parent should be rejected")
    UPDATE expression_child_code SET keyvalue = "aB" WHERE id = 1
    TRY
        UPDATE expression_child_code SET keyvalue = "ZZ" WHERE id = 1
        Xunit.Assert.True(FALSE, "An expression-key child update with no parent should fail")
    CATCH ex AS Error
        Xunit.Assert.Equal(1539u, ex:SubCode)
    END TRY
    GO 1
    VAR codeArea := (XSharp.RDD.DBFVFP)RuntimeState.Workareas:CurrentWorkarea
    RuntimeState.LastRddError := NULL
    Xunit.Assert.False(codeArea:PutValue(2, "ZZ"), "Direct RDD updates must enforce expression-key Restrict Insert")
    Xunit.Assert.Equal(1539u, ((Error)RuntimeState.LastRddError):SubCode)
    RuntimeState.LastRddError := NULL
    Xunit.Assert.Equal("aB", ((STRING)FieldGet(2)):TrimEnd())
    USE IN expression_child_code

    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", amountPath, "expression_child_amount", FALSE, FALSE))
    INSERT INTO expression_child_amount (id, keyvalue) SELECT 2, amount FROM expression_parent WHERE id = 1
    LOCAL amountRejected := FALSE AS LOGIC
    TRY
        INSERT INTO expression_child_amount VALUES (3, 99)
    CATCH ex AS Error
        amountRejected := TRUE
        Xunit.Assert.Equal(1539u, ex:SubCode)
    END TRY
    Xunit.Assert.True(amountRejected, "An unmatched numeric expression key should be rejected")
    USE IN expression_child_amount

    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", datePath, "expression_child_date", FALSE, FALSE))
    INSERT INTO expression_child_date (id, keyvalue) SELECT 2, work_date FROM expression_parent WHERE id = 1
    LOCAL dateRejected := FALSE AS LOGIC
    TRY
        INSERT INTO expression_child_date VALUES (3, DATE() - 5)
    CATCH ex AS Error
        dateRejected := TRUE
        Xunit.Assert.Equal(1539u, ex:SubCode)
    END TRY
    Xunit.Assert.True(dateRejected, "An unmatched date expression key should be rejected")
    USE IN expression_child_date

    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", stampPath, "expression_child_stamp", FALSE, FALSE))
    INSERT INTO expression_child_stamp (id, keyvalue) SELECT 2, stamp FROM expression_parent WHERE id = 1
    LOCAL stampRejected := FALSE AS LOGIC
    TRY
        INSERT INTO expression_child_stamp VALUES (3, DATETIME():AddDays(5))
    CATCH ex AS Error
        stampRejected := TRUE
        Xunit.Assert.Equal(1539u, ex:SubCode)
    END TRY
    Xunit.Assert.True(stampRejected, "An unmatched datetime expression key should be rejected")
    USE IN expression_child_stamp

    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", pricePath, "expression_child_price", FALSE, FALSE))
    INSERT INTO expression_child_price (id, keyvalue) SELECT 2, price FROM expression_parent WHERE id = 1
    LOCAL priceRejected := FALSE AS LOGIC
    TRY
        INSERT INTO expression_child_price VALUES (3, 99)
    CATCH ex AS Error
        priceRejected := TRUE
        Xunit.Assert.Equal(1539u, ex:SubCode)
    END TRY
    Xunit.Assert.True(priceRejected, "An unmatched currency expression key should be rejected")
    USE IN expression_child_price

    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", enabledPath, "expression_child_enabled", FALSE, FALSE))
    INSERT INTO expression_child_enabled (id, keyvalue) SELECT 2, enabled FROM expression_parent WHERE id = 1
    LOCAL enabledRejected := FALSE AS LOGIC
    TRY
        INSERT INTO expression_child_enabled VALUES (3, TRUE)
    CATCH ex AS Error
        enabledRejected := TRUE
        Xunit.Assert.Equal(1539u, ex:SubCode)
    END TRY
    Xunit.Assert.True(enabledRejected, "An unmatched logical expression key should be rejected")
    USE IN expression_child_enabled

    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", parentPath, "expression_parent", FALSE, FALSE))
    UPDATE expression_parent SET code = "aB" WHERE id = 1
    LOCAL parentUpdateRejected := FALSE AS LOGIC
    TRY
        UPDATE expression_parent SET code = "ZZ" WHERE id = 1
    CATCH ex AS Error
        parentUpdateRejected := TRUE
        Xunit.Assert.Contains("Update restrict", ex:Message)
    END TRY
    Xunit.Assert.True(parentUpdateRejected, "A referenced expression key update should be restricted")
    SELECT expression_parent
    GO 1
    VAR parentArea := (XSharp.RDD.DBFVFP)RuntimeState.Workareas:CurrentWorkarea
    RuntimeState.LastRddError := NULL
    Xunit.Assert.False(parentArea:PutValue(2, "ZZ"), "Direct RDD parent updates must enforce expression-key Restrict Update")
    RuntimeState.LastRddError := NULL
    LOCAL parentDeleteRejected := FALSE AS LOGIC
    TRY
        DELETE FROM expression_parent WHERE id = 1
    CATCH ex AS Error
        parentDeleteRejected := TRUE
        Xunit.Assert.Contains("Delete restrict", ex:Message)
    END TRY
    Xunit.Assert.True(parentDeleteRejected, "A parent with expression-key children should be restricted")
    GO 1
    Xunit.Assert.Equal("aB", ((STRING)FieldGet(2)):TrimEnd())
    Xunit.Assert.False(Deleted())
    AssertNoRiCascadeWorkareas()

    FOREACH VAR child IN <XSharp.RDD.DbcTable>{codeChild, amountChild, dateChild, stampChild, priceChild, enabledChild}
        SetExpressionRiPolicy(child, "ICI")
    NEXT
    USE IN expression_parent
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", parentPath, "expression_parent", FALSE, FALSE))
    DELETE FROM expression_parent WHERE id = 1
    Xunit.Assert.True(Deleted())
    AssertNoRiCascadeWorkareas()

    AssertExpressionRowsDeleted(codePath, "expression_child_code", 3u)
    AssertExpressionRowsDeleted(amountPath, "expression_child_amount", 2u)
    AssertExpressionRowsDeleted(datePath, "expression_child_date", 2u)
    AssertExpressionRowsDeleted(stampPath, "expression_child_stamp", 2u)
    AssertExpressionRowsDeleted(pricePath, "expression_child_price", 2u)
    AssertExpressionRowsDeleted(enabledPath, "expression_child_enabled", 2u)
    USE IN expression_parent

    CREATE TABLE expression_self_parent (id I PRIMARY KEY)
    CREATE TABLE expression_self (id I PRIMARY KEY, parent_id I NULL REFERENCES expression_self_parent)
    INSERT INTO expression_self VALUES (1, NULL)
    INSERT INTO expression_self VALUES (2, 1)
    INSERT INTO expression_self VALUES (3, 2)
    CreateExpressionRiCandidateTag("id_expr", "id + 1")
    INDEX ON parent_id + 1 TAG par_expr
    VAR selfTable := database:FindTable("expression_self")
    MarkRiCandidateTag(selfTable, "id_expr")
    VAR selfRelation := selfTable:Relations[0]
    selfRelation:Properties:Add(XSharp.RDD.DatabasePropertyType.RelatedTable, selfTable:ObjectName)
    selfRelation:Properties:Add(XSharp.RDD.DatabasePropertyType.RelatedTag, "id_expr")
    selfRelation:Properties:Add(XSharp.RDD.DatabasePropertyType.RelatedChild, "par_expr")
    selfRelation:RIInfo := "ICI"
    selfTable:Properties:Add(XSharp.RDD.DatabasePropertyType.DeleteTrigger, "__ri_delete_expression_self()")
    VAR selfPath := System.IO.Path.GetFullPath(System.IO.Path.Combine(databaseDirectory, selfTable:Path))
    USE IN expression_self
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", selfPath, "expression_self", FALSE, FALSE))
    DELETE FROM expression_self WHERE id = 1
    FOR LOCAL recordNumber := 1 AS DWORD TO 3u
        GO recordNumber
        Xunit.Assert.True(Deleted(), "Expression-key cascade delete should work for self-relations")
    NEXT
    AssertNoRiCascadeWorkareas()
    RETURN

FUNCTION SetExpressionRiRelation(table AS XSharp.RDD.DbcTable, parentTag AS STRING, childTag AS STRING, policy AS STRING) AS VOID
    VAR relation := table:Relations[0]
    relation:Properties:Add(XSharp.RDD.DatabasePropertyType.RelatedTag, parentTag)
    relation:Properties:Add(XSharp.RDD.DatabasePropertyType.RelatedChild, childTag)
    relation:RIInfo := policy
    RETURN

FUNCTION SetExpressionRiPolicy(table AS XSharp.RDD.DbcTable, policy AS STRING) AS VOID
    VAR relation := table:Relations[0]
    relation:RIInfo := policy
    RETURN

FUNCTION MarkRiCandidateTag(table AS XSharp.RDD.DbcTable, tagName AS STRING) AS VOID
    VAR index := XSharp.RDD.DbcIndex{}
    index:ObjectName := tagName
    index:Properties:Add(XSharp.RDD.DatabasePropertyType.IsUnique, TRUE)
    table:Indexes:Add(index)
    RETURN

FUNCTION CreateExpressionRiCandidateTag(tagName AS STRING, expression AS STRING) AS VOID
    VAR info := XSharp.RDD.Support.DbOrderCreateInfo{}
    info:BagName := System.IO.Path.ChangeExtension((STRING)DbInfo(DBI_FULLPATH), ".cdx")
    info:Order := tagName
    info:Expression := expression
    info:Candidate := TRUE
    VAR rdd := (XSharp.RDD.IRdd)RuntimeState.Workareas:CurrentWorkarea
    IF !rdd:OrderCreate(info)
        THROW Exception{"Could not create candidate tag " + tagName}
    ENDIF
    RETURN

FUNCTION AssertExpressionRowsDeleted(path AS STRING, tableName AS STRING, expectedRecordCount AS DWORD) AS VOID
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", path, "ri_expression_check", FALSE, FALSE))
    VAR recordCount := (DWORD)RecCount()
    Xunit.Assert.Equal(expectedRecordCount, recordCount)
    FOR LOCAL recordNumber := 1 AS DWORD TO recordCount
        GO recordNumber
        Xunit.Assert.True(Deleted(), "Expression-key cascade delete should delete " + tableName)
    NEXT
    DbCloseArea()
    RETURN

FUNCTION SetSelfRelation(table AS XSharp.RDD.DbcTable, policy AS STRING, parentTag := "id" AS STRING) AS VOID
    FOREACH VAR relation IN table:Relations
        relation:Properties:Add(XSharp.RDD.DatabasePropertyType.RelatedTable, table:ObjectName)
        relation:Properties:Add(XSharp.RDD.DatabasePropertyType.RelatedTag, parentTag)
        relation:RIInfo := policy
    NEXT
    RETURN

FUNCTION AssertNoRiCascadeWorkareas() AS VOID
    FOREACH VAR number IN RuntimeState.DataSession:OpenAliases:Values
        IF RuntimeState.DataSession:GetRDD(number) IS XSharp.RDD.DBFVFP VAR area
            Xunit.Assert.False(area:Alias:StartsWith("_RI", StringComparison.OrdinalIgnoreCase), ;
                "A temporary cascade workarea was left open")
        ENDIF
    NEXT
    RETURN

FUNCTION TestCreateChecks() AS VOID
    // VFP stores inclusive comparisons in its catalog with the equals sign first.
    CREATE CURSOR stored_rule (qty I CHECK qty >= 0)
    VAR storedRdd := RuntimeState.Workareas:CurrentWorkarea
    storedRdd:GetField(1):Properties:Add(XSharp.RDD.DatabasePropertyType.RuleExpression, 'qty=>0 AND qty=<5 AND "=>" == "=>"')
    INSERT INTO stored_rule VALUES (2)
    TRY
        INSERT INTO stored_rule VALUES (6)
        Xunit.Assert.True(FALSE, "Expected the stored upper bound to reject the row")
    CATCH ex AS Error
        Xunit.Assert.Equal(1582u, ex:SubCode)
    END TRY
    Xunit.Assert.Equal(1, (INT)RecCount())

    CREATE CURSOR checkedrows (cap I DEFAULT 5, qty I NULL CHECK qty < cap ERROR "quantity", ;
        note M, CHECK qty >= 0 ERROR "record")
    INSERT INTO checkedrows (qty, cap, note) VALUES (2, 5, "original")
    INSERT INTO checkedrows (qty) VALUES (NULL)
    TRY
        INSERT INTO checkedrows (qty) VALUES (8)
        Xunit.Assert.True(FALSE, "Expected field CHECK failure")
    CATCH ex AS Error
        Xunit.Assert.Equal(1582u, ex:SubCode)
        Xunit.Assert.Contains("quantity", ex:Message)
    END TRY
    Xunit.Assert.Equal(2, (INT)RecCount())
    INDEX ON cap TAG CheckedCap
    SET ORDER TO 0
    GO TOP
    TRY
        UPDATE checkedrows SET note = "changed", qty = -1 WHERE qty == 2
        Xunit.Assert.True(FALSE, "Expected record CHECK failure")
    CATCH ex AS Error
        Xunit.Assert.Equal(1583u, ex:SubCode)
    END TRY
    GO TOP
    Xunit.Assert.Equal(2, (INT)FieldGet(2))
    Xunit.Assert.Equal("original", (STRING)FieldGet(3))
    TRY
        REPLACE cap WITH 1, qty WITH 3
        Xunit.Assert.True(FALSE, "Expected REPLACE CHECK failure")
    CATCH ex AS Error
        Xunit.Assert.Equal(1582u, ex:SubCode)
    END TRY
    Xunit.Assert.Equal(5, (INT)FieldGet(1))
    UPDATE checkedrows SET cap = 9, qty = 8 WHERE qty == 2
    GO TOP
    Xunit.Assert.Equal(8, (INT)FieldGet(2))
    OrdSetFocus("CheckedCap")
    Xunit.Assert.True(DbSeek(9))
    Xunit.Assert.Equal(8, (INT)FieldGet(2))
    SET ORDER TO 0
    TRY
        UPDATE checkedrows SET qty = IIF(cap == 9, 6, -1)
        Xunit.Assert.True(FALSE, "Expected second row CHECK failure")
    CATCH ex AS Error
        Xunit.Assert.Equal(1583u, ex:SubCode)
    END TRY
    GO TOP
    Xunit.Assert.Equal(6, (INT)FieldGet(2))
    GO BOTTOM
    Xunit.Assert.True(IsNull(FieldGet(2)))

    CREATE CURSOR blankcheck (n I CHECK n > 0)
    TRY
        APPEND BLANK
        Xunit.Assert.True(FALSE, "Expected blank CHECK failure")
    CATCH ex AS Error
        Xunit.Assert.Equal(1582u, ex:SubCode)
    END TRY
    Xunit.Assert.Equal(0, (INT)RecCount())
    LOCAL values := {3} AS ARRAY
    INSERT INTO blankcheck FROM ARRAY values
    LOCAL n := 4 AS INT
    INSERT INTO blankcheck FROM MEMVAR
    Xunit.Assert.Equal(n, (INT)FieldGet(1))
    VAR obj := XSharp.VFP.Empty{}
    AddProperty(obj, "n", 5)
    INSERT INTO blankcheck FROM NAME obj
    CREATE CURSOR checksource (n I)
    INSERT INTO checksource VALUES (6)
    INSERT INTO blankcheck SELECT n FROM checksource
    SELECT blankcheck
    Xunit.Assert.Equal(4, (INT)RecCount())

    VAR databasePath := System.IO.Path.Combine(SetDefault(), "Checks.dbc")
    Xunit.Assert.True(XSharp.RDD.Dbc.Create(databasePath))
    Xunit.Assert.True(XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE))
    XSharp.RDD.Dbc.Select("Checks")
    CREATE TABLE checkedtable (id I AUTOINC CHECK id > 0, long_quantity I CHECK long_quantity >= 0, ;
        cap I DEFAULT 5, CHECK long_quantity < cap)
    VAR tablePath := (STRING)DbInfo(DBI_FULLPATH)
    USE IN checkedtable
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "checkedtable", TRUE, FALSE))
    INSERT INTO checkedtable (long_quantity) VALUES (1)
    Xunit.Assert.Equal(1, (INT)FieldGet(1))
    TRY
        INSERT INTO checkedtable (long_quantity) VALUES (8)
        Xunit.Assert.True(FALSE, "Expected reopened table CHECK failure")
    CATCH ex AS Error
        Xunit.Assert.Equal(1583u, ex:SubCode)
    END TRY
    Xunit.Assert.Equal(1, (INT)RecCount())
    TRY
        CREATE TABLE checkedfree FREE (n I CHECK n > 0)
        Xunit.Assert.True(FALSE, "Expected free table rejection")
    CATCH ex AS Error
        Xunit.Assert.Equal(1580u, ex:SubCode)
    END TRY
    Xunit.Assert.False(System.IO.File.Exists(System.IO.Path.Combine(SetDefault(), "checkedfree.dbf")))
    CREATE TABLE direct_rule_rows (id I, qty I DEFAULT 5 CHECK qty >= 0, label C(12) DEFAULT "new" CHECK label != "bad")
    DbAppend()
    FieldPut(1, 1)
    DbAppend()
    FieldPut(1, 2)
    VAR directRulePath := (STRING)DbInfo(DBI_FULLPATH)
    DbCloseArea("direct_rule_rows")
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", directRulePath, "direct_rule_rows", TRUE, FALSE))
    // VFP rejects the bad FieldPut while preserving the appended row and its prior values.
    DbAppend()
    FieldPut(1, 3)
    RuntimeState.LastRddError := NULL
    VAR directCheckRejected := FALSE
    TRY
        FieldPut(2, -1)
    CATCH AS Error
        directCheckRejected := TRUE
    END TRY
    IF !directCheckRejected .AND. RuntimeState.LastRddError != NULL
        directCheckRejected := TRUE
    ENDIF
    Xunit.Assert.True(directCheckRejected, "A direct FieldPut violating a persisted CHECK must fail")
    Xunit.Assert.Equal(3, (INT)RecCount())
    Xunit.Assert.Equal(3, (INT)FieldGet(1))
    Xunit.Assert.Equal(5, (INT)FieldGet(2))
    RuntimeState.LastRddError := NULL
    FieldPut(2, 4)
    DbCommit()
    Xunit.Assert.Equal(4, (INT)FieldGet(2))
    Xunit.Assert.Equal(3, (INT)RecCount())
    RETURN

FUNCTION TestCreateDefaults() AS VOID
    CREATE CURSOR default_rows (id I, qty I NULL DEFAULT (3 + 4), label C(10) DEFAULT "new")
    INSERT INTO default_rows (id) VALUES (10)
    Xunit.Assert.Equal(7, (INT)FieldGet(2))
    Xunit.Assert.Equal("new", AllTrim((STRING)FieldGet(3)))
    INSERT INTO default_rows VALUES (11, NULL, "given")
    Xunit.Assert.True(IsNull(FieldGet(2)))
    Xunit.Assert.Equal("given", AllTrim((STRING)FieldGet(3)))
    APPEND BLANK
    Xunit.Assert.Equal(7, (INT)FieldGet(2))
    LOCAL values := {12} AS ARRAY
    INSERT INTO default_rows FROM ARRAY values
    Xunit.Assert.Equal(7, (INT)FieldGet(2))
    CREATE CURSOR default_src (id I)
    INSERT INTO default_src VALUES (13)
    INSERT INTO default_rows (id) SELECT id FROM default_src
    SELECT default_rows
    GO BOTTOM
    Xunit.Assert.Equal(7, (INT)FieldGet(2))

    LOCAL id := 14 AS INT
    INSERT INTO default_rows FROM MEMVAR
    Xunit.Assert.Equal(id, (INT)FieldGet(1))
    Xunit.Assert.Equal(7, (INT)FieldGet(2))
    VAR obj := XSharp.VFP.Empty{}
    AddProperty(obj, "id", 15)
    AddProperty(obj, "label", "object")
    INSERT INTO default_rows FROM NAME obj
    Xunit.Assert.Equal(7, (INT)FieldGet(2))
    Xunit.Assert.Equal("object", AllTrim((STRING)FieldGet(3)))

    PRIVATE sqlDefaultSeed
    sqlDefaultSeed := 17
    CREATE CURSOR default_expr (id I, note M DEFAULT "default memo", qty I DEFAULT m.sqlDefaultSeed)
    APPEND BLANK
    Xunit.Assert.Equal(17, (INT)FieldGet(3))
    Xunit.Assert.Equal("default memo", (STRING)FieldGet(2))
    REPLACE note WITH "original"
    sqlDefaultSeed := 19
    APPEND BLANK
    Xunit.Assert.Equal(19, (INT)FieldGet(3))
    GO TOP
    Xunit.Assert.Equal("original", (STRING)FieldGet(2))
    sqlDefaultSeed := "invalid"
    INSERT INTO default_expr (id, qty) VALUES (16, 5)
    LOCAL appendFailed := FALSE AS LOGIC
    TRY
        INSERT INTO default_expr (id) VALUES (17)
    CATCH
        appendFailed := TRUE
    END TRY
    Xunit.Assert.True(appendFailed)
    Xunit.Assert.Equal(3, (INT)RecCount())
    Xunit.Assert.Equal("DEFAULT_EXPR", Alias())
    sqlDefaultSeed := 21
    APPEND BLANK
    Xunit.Assert.Equal(21, (INT)FieldGet(3))

    VAR databasePath := System.IO.Path.Combine(SetDefault(), "DefaultSchema.dbc")
    Xunit.Assert.True(XSharp.RDD.Dbc.Create(databasePath))
    Xunit.Assert.True(XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE))
    XSharp.RDD.Dbc.Select("DefaultSchema")
    CREATE TABLE DefaultTable NAME LongDefaultTable (id I AUTOINC DEFAULT 99, qty I DEFAULT 8)
    VAR registered := XSharp.RDD.DbcManager.ActiveDatabase:FindTable("LongDefaultTable")
    Xunit.Assert.Equal("8", registered:Fields[1]:Properties:GetValue<STRING>(XSharp.RDD.DatabasePropertyType.DefaultValue):Trim())
    VAR tablePath := (STRING)DbInfo(DBI_FULLPATH)
    USE IN DefaultTable
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "DefaultTable", TRUE, FALSE))
    APPEND BLANK
    Xunit.Assert.Equal(1, (INT)FieldGet(1))
    Xunit.Assert.Equal(8, (INT)FieldGet(2))
    LOCAL rejected := FALSE AS LOGIC
    TRY
        CREATE TABLE DefaultFree FREE (qty I DEFAULT 8)
    CATCH
        rejected := TRUE
    END TRY
    Xunit.Assert.True(rejected)
    Xunit.Assert.False(System.IO.File.Exists(System.IO.Path.Combine(SetDefault(), "DefaultFree.dbf")))
    Xunit.Assert.Equal("DEFAULTTABLE", Alias())
    RETURN

FUNCTION TestCreateAutoIncrement() AS VOID
    CREATE CURSOR autokeys (DefaultId I AUTOINC, ZeroId I AUTOINC NEXTVALUE 0, ;
        OffsetId I AUTOINC NEXTVALUE - 4 STEP + 255, Label C(8))
    INSERT INTO autokeys (Label) VALUES ("first")
    INSERT INTO autokeys (Label) VALUES ("second")
    VerifyTable(2, "AUTOINC cursor counters", FALSE, {{1, 0, -4, "first"}, {2, 1, 251, "second"}})

    SELECT DefaultId, ZeroId, OffsetId FROM autokeys ORDER BY DefaultId INTO CURSOR copiedkeys READWRITE
    VerifyTable(2, "AUTOINC projections preserve stored values", FALSE, {{1, 0, -4}, {2, 1, 251}})
    INSERT INTO copiedkeys VALUES (40, 50, 60)
    SELECT * FROM autokeys ORDER BY DefaultId INTO CURSOR wildcardkeys
    VerifyTable(2, "Wildcard AUTOINC projections preserve stored values", FALSE, ;
        {{1, 0, -4, "first"}, {2, 1, 251, "second"}})
    DbSelectArea("autokeys")

    FOREACH VAR clause IN <STRING>{"I AUTOINC NEXTVALUE", "I AUTOINC STEP 3", ;
            "I AUTOINC NEXTVALUE 10 STEP", "I AUTOINC AUTOINC", ;
            "I AUTOINC NEXTVALUE 10 STEP 0", "I AUTOINC NEXTVALUE 10 STEP -1", ;
            "I AUTOINC NEXTVALUE 10 STEP 256", "I AUTOINC NEXTVALUE 2147483648", ;
            "I AUTOINC NEXTVALUE -2147483648", "I AUTOINC NEXTVALUE 1+2", ;
            "I AUTOINC NEXTVALUE 2.5", "I NULL AUTOINC", "N(8) AUTOINC"}
        VAR cursorCommand := "CREATE CURSOR autokeys (Id " + clause + ")"
        VAR tableCommand := "CREATE TABLE AutoRejected FREE (Id " + clause + ", Note M)"
        VerifyRejectedAutoIncrement(cursorCommand, TRUE)
        VerifyRejectedAutoIncrement(tableCommand, FALSE)
        XunitAssert.Equal("AUTOKEYS", Alias())
        XunitAssert.Equal(2, (INT)RecCount())
        FOREACH VAR extension IN <STRING>{".dbf", ".fpt", ".cdx"}
            XunitAssert.False(System.IO.File.Exists(System.IO.Path.Combine(SetDefault(), "AutoRejected" + extension)))
        NEXT
    NEXT

    VAR databasePath := System.IO.Path.Combine(SetDefault(), "AutoSchema.dbc")
    XunitAssert.True(XSharp.RDD.Dbc.Create(databasePath))
    XunitAssert.True(XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE))
    XSharp.RDD.Dbc.Select("AutoSchema")
    CREATE TABLE PersistKeys (Id I AUTOINC NEXTVALUE 10 STEP 3, PlainId I AUTOINC, Label C(8))
    XunitAssert.NotNull(XSharp.RDD.DbcManager.ActiveDatabase:FindTable("PersistKeys"))
    INSERT INTO PersistKeys (Label) VALUES ("first")
    LOCAL persistedPath := DbInfo(DBI_FULLPATH) AS STRING
    VAR invalidOverwrite := "CREATE TABLE PersistKeys (Id I AUTOINC NEXTVALUE 1 STEP 0)"
    VerifyRejectedAutoIncrement(invalidOverwrite, FALSE)
    XunitAssert.Equal("PERSISTKEYS", Alias())
    XunitAssert.Equal(1, (INT)RecCount())
    DbCloseArea("PersistKeys")
    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", persistedPath, "PersistKeys", TRUE, FALSE))
    INSERT INTO PersistKeys (Label) VALUES ("second")
    VerifyTable(2, "AUTOINC counters persist after reopen", TRUE, {{10, 1, "first"}, {13, 2, "second"}})
    RETURN

FUNCTION TestAutoIncrementExhaustion() AS VOID
    CREATE TABLE AutoLimit FREE (FirstId I AUTOINC NEXTVALUE 10, ;
        LimitId I AUTOINC NEXTVALUE 2147483646, LastId I AUTOINC NEXTVALUE 20, Label C(8))
    VAR tablePath := (STRING)DbInfo(DBI_FULLPATH)
    INSERT INTO AutoLimit (Label) VALUES ("last")
    LOCAL previousTally := _TALLY AS INT
    LOCAL insertFailed := FALSE AS LOGIC
    TRY
        INSERT INTO AutoLimit (Label) VALUES ("overflow")
    CATCH error AS XSharp.Error
        XunitAssert.Equal((DWORD)EG_NUMOVERFLOW, error:Gencode)
        insertFailed := TRUE
    END TRY
    XunitAssert.True(insertFailed)
    XunitAssert.True(Eof())
    XunitAssert.Equal(2, (INT)RecNo())
    XunitAssert.Equal(previousTally, (INT)_TALLY)
    XunitAssert.Equal(1, (INT)RecCount())
    XunitAssert.Equal(12, (INT)DbFieldInfo(DBS_COUNTER, 1))
    XunitAssert.Equal(Int32.MaxValue, (INT)DbFieldInfo(DBS_COUNTER, 2))
    XunitAssert.Equal(21, (INT)DbFieldInfo(DBS_COUNTER, 3))

    USE IN AutoLimit
    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "AutoLimit", TRUE, FALSE))
    APPEND BLANK
    VerifyAutoIncrementAppendError()
    XunitAssert.True(Eof())
    XunitAssert.Equal(1, (INT)RecCount())
    XunitAssert.Equal(13, (INT)DbFieldInfo(DBS_COUNTER, 1))
    XunitAssert.Equal(Int32.MaxValue, (INT)DbFieldInfo(DBS_COUNTER, 2))
    XunitAssert.Equal(21, (INT)DbFieldInfo(DBS_COUNTER, 3))
    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", tablePath, "AutoLimitPeer", TRUE, FALSE))
    DbFieldInfo(DBS_COUNTER, 2, 100)
    APPEND BLANK
    XunitAssert.Equal(2, (INT)RecCount())
    XunitAssert.Equal(13, (INT)FieldGet(1))
    XunitAssert.Equal(100, (INT)FieldGet(2))
    XunitAssert.Equal(21, (INT)FieldGet(3))

    CREATE CURSOR AutoStepLimit (Id I AUTOINC NEXTVALUE 2147483646 STEP 2)
    APPEND BLANK
    VerifyAutoIncrementAppendError()
    XunitAssert.True(Eof())
    XunitAssert.Equal(0, (INT)RecCount())
    XunitAssert.Equal(2147483646, (INT)DbFieldInfo(DBS_COUNTER, 1))
    RETURN

STATIC FUNCTION VerifyAutoIncrementAppendError() AS VOID
    LOCAL appendError := RuntimeState.LastRddError AS Exception
    XunitAssert.True(NetErr())
    IF !(appendError IS XSharp.Error VAR rddError)
        THROW Exception{"APPEND BLANK did not record an RDD error"}
    ENDIF
    XunitAssert.Equal((DWORD)EG_NUMOVERFLOW, rddError:Gencode)
    RETURN

STATIC FUNCTION VerifyRejectedAutoIncrement(command AS STRING, isCursor AS LOGIC) AS VOID
    TRY
        IF isCursor
            PRIVATE cursorSpec := command:Substring(14)
            CREATE CURSOR &cursorSpec
        ELSE
            PRIVATE tableSpec := command:Substring(13)
            CREATE TABLE &tableSpec
        ENDIF
    CATCH AS Error
        RETURN
    END TRY
    THROW Exception{"Expected CREATE to reject " + command}

FUNCTION CleanupSalesmanTable() AS VOID
    IF Used("SALESMAN")
        DbCloseArea("SALESMAN")
    ENDIF

    LOCAL tablePath := "Salesman.DBF" AS STRING
    LOCAL defaultPath := SetDefault() AS STRING
    IF !String.IsNullOrEmpty(defaultPath)
        tablePath := System.IO.Path.Combine(defaultPath, tablePath)
    ENDIF
    tablePath := System.IO.Path.GetFullPath(tablePath)

    FOREACH VAR extension IN <STRING>{".DBF", ".FPT", ".CDX"}
        VAR filePath := System.IO.Path.ChangeExtension(tablePath, extension)
        IF System.IO.File.Exists(filePath)
            System.IO.File.Delete(filePath)
        ENDIF
    NEXT
    RETURN

FUNCTION TestCreateTables() AS VOID
    CREATE CURSOR schema_ints (Id I)
    CREATE CURSOR schema_doubles (Id B)
    INSERT INTO schema_ints VALUES (1)
    INSERT INTO schema_doubles VALUES (2)
    VAR previousDelta := RuntimeState.FloatDelta
    TRY
        RuntimeState.FloatDelta := 0.01
        SELECT Id FROM schema_ints UNION ALL SELECT Id FROM schema_doubles ;
            ORDER BY Id INTO CURSOR merged_schema
        VerifyTable(2, "FLOATDELTA must not affect UNION schema compatibility", FALSE, {{1}, {2}})
    FINALLY
        RuntimeState.FloatDelta := previousDelta
    END TRY

    CREATE TABLE AlterDeleted FREE (Id I, Label C(8))
    INSERT INTO AlterDeleted VALUES (3, "third")
    INSERT INTO AlterDeleted VALUES (1, "first")
    INSERT INTO AlterDeleted VALUES (2, "second")
    INDEX ON Id TAG IdTag
    DELETE FROM AlterDeleted WHERE Id >= 2
    VAR previousDeleted := SetDeleted()
    VAR previousAutoOrder := RuntimeState.AutoOrder
    TRY
        SetDeleted(TRUE)
        RuntimeState.AutoOrder := 1
        ALTER TABLE AlterDeleted ADD COLUMN Extra I
        ALTER TABLE AlterDeleted ALTER COLUMN Label C(5)
        ALTER TABLE AlterDeleted DROP COLUMN Extra
        XunitAssert.True(SetDeleted())
        XunitAssert.Equal(1, RuntimeState.AutoOrder)
        DbSelectArea("AlterDeleted")
        XunitAssert.Equal(3, (INT)RecCount())
        FOR LOCAL recordNumber := 1 AS INT TO 3
            DbGoTo(recordNumber)
            XunitAssert.Equal(recordNumber != 2, Deleted())
            XunitAssert.Equal(IIF(recordNumber == 1, 3, recordNumber - 1), (INT)FieldGet(1))
        NEXT
        SELECT Id FROM AlterDeleted INTO CURSOR visible_alter
        VerifyTable(1, "SQL visibility after ALTER preserves deleted rows", FALSE, {{1}})
    FINALLY
        SetDeleted(previousDeleted)
        RuntimeState.AutoOrder := previousAutoOrder
    END TRY

    CREATE TABLE Customers FREE (CustId I, CustName C(20))
    INSERT INTO Customers VALUES (1, "Microsoft")
    INSERT INTO Customers VALUES (2, "Google")

    CREATE TABLE Orders FREE (OrderId I, CustId I, OrderAmt Y, OrderQty I, OrderCode C(8))
    INSERT INTO Orders VALUES (1, 1, 100, 10, "19010101")
    INSERT INTO Orders VALUES (2, 1, 200, 20, "19010202")
    INSERT INTO Orders VALUES (3, 2, 200, 20, "19010202")

    UPDATE Orders SET OrderAmt = OrderAmt * 1.1 FROM Customers ;
        WHERE Orders.CustId = Customers.CustId AND Customers.CustName = "Microsoft"

    SELECT OrderId, OrderAmt FROM Orders ORDER BY OrderId INTO CURSOR revised_orders
    VerifyTable(3, "UPDATE FROM should change only the matching customer's orders", TRUE, ;
        {{1, 110.00}, {2, 220.00}, {3, 200.00}})

    ALTER TABLE Orders ADD OrderDate D NULL
    ALTER TABLE Orders ADD COLUMN DeliveryDt T
    ALTER TABLE Orders DROP COLUMN OrderAmt
    ALTER TABLE Orders ALTER COLUMN OrderCode C(5)

    VerifyFieldType("Orders", "OrderDate", "D:0", "ALTER ADD should create a date field")
    VerifyFieldNullability("Orders", "OrderDate", TRUE, "ALTER ADD should preserve NULL")
    VerifyFieldType("Orders", "DeliveryDt", "T", "ALTER ADD should create a datetime field")
    XunitAssert.Equal(0, (INT)("Orders")->FieldPos("OrderAmt"))
    VAR codePosition := ("Orders")->FieldPos("OrderCode")
    XunitAssert.Equal(5, (INT)("Orders")->DbStruct()[codePosition][3])

    SELECT OrderId, CustId, OrderQty, OrderCode FROM Orders ORDER BY OrderId INTO CURSOR altered_orders
    VerifyTable(3, "ALTER TABLE should preserve retained data and truncate the resized field", TRUE, ;
        {{1, 1, 10, "19010"}, {2, 1, 20, "19010"}, {3, 2, 20, "19010"}})
    RETURN
