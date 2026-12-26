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
    VAR oldPath := (STRING)DbInfo(DBI_FULLPATH)
    VAR oldIndex := System.IO.Path.ChangeExtension(oldPath, ".cdx")
    Xunit.Assert.False(System.IO.File.Exists(oldIndex))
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
    Xunit.Assert.False(System.IO.File.Exists(oldIndex))
    GO 2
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
    Xunit.Assert.True(System.IO.File.Exists(oldIndex))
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
    Xunit.Assert.False(System.IO.File.Exists(oldIndex))

    CREATE TABLE ambiguous_key FREE (id I UNIQUE)
    INSERT INTO ambiguous_key VALUES (1)
    VAR freeUniquePath := (STRING)DbInfo(DBI_FULLPATH)
    USE IN ambiguous_key
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", freeUniquePath, "ambiguous_key", TRUE, FALSE))
    Xunit.Assert.True((LOGIC)DbOrderInfo(XSharp.RDD.Enums.DbOrder_Info.DBOI_CANDIDATE, NIL, 1))
    Xunit.Assert.False((LOGIC)DbOrderInfo(XSharp.RDD.Enums.DbOrder_Info.DBOI_CUSTOM, NIL, 1))
    TRY
        INSERT INTO ambiguous_key VALUES (1)
        Xunit.Assert.True(FALSE, "Expected free-table UNIQUE enforcement after reopen on DBFVFP")
    CATCH ex AS Error
        Xunit.Assert.Equal(1884u, ex:SubCode)
    END TRY
    INSERT INTO ambiguous_key VALUES (2)
    Xunit.Assert.Equal(2, (INT)RecCount())
    USE IN ambiguous_key

    // Verify DBFCDX preserves legacy Comix custom semantics for the 0x04 CDX flag.
    VAR cdxCustomPath := System.IO.Path.Combine(SetDefault(), "cdx_custom_compat.dbf")
    Xunit.Assert.True(DbCreate(cdxCustomPath, {{"ID", "N", 8, 0}}, "DBFCDX"))
    Xunit.Assert.True(DbUseArea(TRUE, "DBFCDX", cdxCustomPath, "cdx_custom", FALSE, FALSE))
    DbAppend()
    FieldPut(1, 1)
    INDEX ON ID TAG custtag CUSTOM
    USE IN cdx_custom
    Xunit.Assert.True(DbUseArea(TRUE, "DBFCDX", cdxCustomPath, "cdx_custom", FALSE, FALSE))
    Xunit.Assert.True((LOGIC)DbOrderInfo(XSharp.RDD.Enums.DbOrder_Info.DBOI_CUSTOM, NIL, 1))
    USE IN cdx_custom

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
    Xunit.Assert.True(((XSharp.RDD.IDbWriteRules)RuntimeState.Workareas:CurrentWorkarea):HasWriteRules, "Expected the DBC rule to activate")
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
    VAR writeRules := (XSharp.RDD.IDbWriteRules)RuntimeState.Workareas:CurrentWorkarea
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
    Xunit.Assert.False(RuntimeState.Workareas:CurrentWorkarea:Delete())
    Xunit.Assert.False(Deleted())
    RuntimeState.LastRddError := NULL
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
            "I AUTOINC NEXTVALUE -2147483648", "I AUTOINC NEXTVALUE 1+", ;
            "I AUTOINC NEXTVALUE 2 STEP 0.99", "I NULL AUTOINC", "N(8) AUTOINC"}
        VAR cursorCommand := "CREATE CURSOR autokeys (Id " + clause + ")"
        VAR tableCommand := "CREATE TABLE AutoRejected FREE (Id " + clause + ", Note M)"
        VerifyRejectedCreate(cursorCommand, TRUE)
        VerifyRejectedCreate(tableCommand, FALSE)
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
    CREATE TABLE PersistKeys (Id I AUTOINC NEXTVALUE 5*2 STEP 7/2, PlainId I AUTOINC, Label C(8))
    XunitAssert.NotNull(XSharp.RDD.DbcManager.ActiveDatabase:FindTable("PersistKeys"))
    INSERT INTO PersistKeys (Label) VALUES ("first")
    LOCAL persistedPath := DbInfo(DBI_FULLPATH) AS STRING
    VAR invalidOverwrite := "CREATE TABLE PersistKeys (Id I AUTOINC NEXTVALUE 1 STEP 0)"
    VerifyRejectedCreate(invalidOverwrite, FALSE)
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

STATIC FUNCTION VerifyRejectedCreate(command AS STRING, isCursor AS LOGIC) AS VOID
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

FUNCTION TestCreateFromArrayAndCodePage() AS VOID
    CREATE CURSOR cp_none CODEPAGE = 0 (id I)
    XunitAssert.Equal(0, (INT)CpDbf())
    USE IN cp_none
    LOCAL ARRAY layout[1, 4]
    layout[1, 1] := "city"
    layout[1, 2] := "C"
    layout[1, 3] := 12
    layout[1, 4] := 0
    CREATE CURSOR cp_source CODEPAGE = 850 FROM ARRAY layout
    XunitAssert.Equal(850, (INT)DbInfo(DBI_CODEPAGE))
    INSERT INTO cp_source VALUES ("café")
    GO TOP
    XunitAssert.Equal("café", Trim((STRING)FieldGet(1)))
    CREATE CURSOR cp_schema (id I, city C(12) NULL, notes M, price N(8,2))
    LOCAL ARRAY metadata[1]
    XunitAssert.Equal(4, (INT)AFields(metadata))
    CREATE TABLE cp_target FREE CODEPAGE = 1252 FROM ARRAY metadata
    INSERT INTO cp_target VALUES (7, .NULL., "memo", 12.34)
    DbCloseArea()
    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", "cp_target.dbf", "cp_read", FALSE, FALSE))
    XunitAssert.Equal(1252, (INT)DbInfo(DBI_CODEPAGE))
    XunitAssert.Equal(7, (INT)FieldGet(1))
    XunitAssert.True(IsNull(FieldGet(2)))
    XunitAssert.Equal("memo", (STRING)FieldGet(3))
    XunitAssert.Equal(12.34, (REAL8)FieldGet(4), 2)
    DbCloseArea()
    CREATE CURSOR cp_auto (id I AUTOINC NEXTVALUE 17 STEP 3, label C(10) NOCPTRANS)
    XunitAssert.Equal(2, (INT)AFields(metadata))
    metadata[1, 18] := "3"
    TRY
        CREATE CURSOR cp_clone FROM ARRAY metadata
        XunitAssert.True(FALSE, "Expected nonnumeric AUTOINC step rejection")
    CATCH ex AS Error
        XunitAssert.Equal(9u, ex:SubCode)
        XunitAssert.Contains("Invalid AUTOINC definition", ex:Message)
    END TRY
    metadata[1, 18] := 256
    TRY
        CREATE CURSOR cp_clone FROM ARRAY metadata
        XunitAssert.True(FALSE, "Expected out-of-range AUTOINC step rejection")
    CATCH ex AS Error
        XunitAssert.Equal(47u, ex:SubCode)
        XunitAssert.Contains("Invalid AUTOINC step", ex:Message)
    END TRY
    XunitAssert.False(Used("cp_clone"))
    XunitAssert.Equal(2, (INT)AFields(metadata))
    CREATE CURSOR cp_clone FROM ARRAY metadata
    INSERT INTO cp_clone (label) VALUES ("one")
    INSERT INTO cp_clone (label) VALUES ("two")
    GO BOTTOM
    XunitAssert.Equal(20, (INT)FieldGet(1))
    layout[1, 3] := -1
    TRY
        CREATE CURSOR cp_source FROM ARRAY layout
        XunitAssert.True(FALSE, "Expected invalid field width rejection")
    CATCH ex AS Error
        XunitAssert.Equal(47u, ex:SubCode)
    END TRY
    DbSelectArea("cp_source")
    XunitAssert.Equal(1, (INT)RecCount())
    LOCAL failed := FALSE AS LOGIC
    TRY
        CREATE TABLE cp_invalid FREE CODEPAGE = 65001 (id I)
    CATCH
        failed := TRUE
    END TRY
    XunitAssert.True(failed)
    XunitAssert.False(System.IO.File.Exists("cp_invalid.dbf"))
    RETURN

FUNCTION TestFieldDescriptorRoundTrip() AS VOID
    LOCAL ARRAY spec[5, 4]
    LOCAL ARRAY metadata[1]
    LOCAL row := 0 AS INT
    FOREACH VAR descriptor IN <STRING>{"I:+", "c:nu", "C:B", "C:ZE", "N:0"}
        row++
        spec[row, 1] := "col" + row:ToString()
        spec[row, 2] := descriptor
        spec[row, 3] := IIF(row == 1, 4, 12)
        spec[row, 4] := 0
    NEXT
    CREATE CURSOR ext_source FROM ARRAY spec
    XunitAssert.Equal(5, (INT)AFields(metadata))
    XunitAssert.Equal("I", (STRING)metadata[1, 2])
    XunitAssert.Equal(1, (INT)metadata[1, 17])
    XunitAssert.Equal(1, (INT)metadata[1, 18])
    XunitAssert.Equal("C:0U", (STRING)metadata[2, 2])
    XunitAssert.True((LOGIC)metadata[2, 5])
    XunitAssert.Equal("C", (STRING)metadata[3, 2])
    XunitAssert.True((LOGIC)metadata[3, 6])
    XunitAssert.Equal("C:ZE", (STRING)metadata[4, 2])
    XunitAssert.Equal("N", (STRING)metadata[5, 2])
    XunitAssert.True((LOGIC)metadata[5, 5])

    metadata[1, 2] := "I:+"
    metadata[1, 17] := 12
    metadata[1, 18] := 3
    metadata[2, 2] := "C:U"
    metadata[4, 5] := TRUE
    CREATE TABLE ext_target FREE FROM ARRAY metadata
    VAR path := (STRING)DbInfo(DBI_FULLPATH)
    VAR sample := Char.ConvertFromUtf32(937) + "abc"
    DbAppend()
    FieldPut(2, sample)
    DbCloseArea()
    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", path, "ext_read", FALSE, FALSE))
    XunitAssert.Equal(sample, Trim((STRING)FieldGet(2)))
    XunitAssert.Equal(12, (INT)FieldGet(1))
    XunitAssert.Equal(5, (INT)AFields(metadata))
    XunitAssert.Equal(15, (INT)metadata[1, 17])
    XunitAssert.Equal(3, (INT)metadata[1, 18])
    XunitAssert.Equal("C:0U", (STRING)metadata[2, 2])
    XunitAssert.True((LOGIC)metadata[3, 6])
    XunitAssert.Equal("C:0ZE", (STRING)metadata[4, 2])
    XunitAssert.True((LOGIC)metadata[4, 5])
    RETURN

FUNCTION TestInvalidFieldDescriptors() AS VOID
    CREATE CURSOR ext_keep (id I)
    INSERT INTO ext_keep VALUES (42)
    LOCAL ARRAY spec[1, 4]
    spec[1, 1] := "payload"
    spec[1, 4] := 0
    FOREACH VAR invalid IN <STRING>{"C:", "C::B", "C:?", "C:UZ!", "CC", "C:BZ+", "I:0+", "C:BU", "N:U", "C:U"}
        spec[1, 2] := invalid
        spec[1, 3] := IIF(invalid == "C:U", 9, 10)
        TRY
            CREATE CURSOR ext_keep FROM ARRAY spec
            XunitAssert.True(FALSE, invalid)
        CATCH ex AS Error
            // Valid descriptors with incompatible AUTOINC attributes fail in the parser.
            XunitAssert.Equal((DWORD)IIF(invalid:EndsWith("+"), 0u, 47u), ex:SubCode)
        END TRY
        XunitAssert.Equal("EXT_KEEP", Alias():ToUpperInvariant())
        XunitAssert.Equal(42, (INT)FieldGet(1))
    NEXT
    RETURN

FUNCTION TestLegacyFieldDescriptors(driver AS STRING) AS VOID
    VAR path := System.IO.Path.Combine(SetDefault(), "ext_legacy.dbf")
    XunitAssert.True(DbCreate(path, {{"Label", "C", 16, 0}, {"Cost", "N", 8, 2}}, driver, TRUE, "ext_legacy"))
    LOCAL ARRAY spec[1]
    XunitAssert.Equal(2, (INT)AFields(spec))
    XunitAssert.Equal("C", (STRING)spec[1, 2])
    XunitAssert.Equal(16, (INT)spec[1, 3])
    XunitAssert.Equal("N", (STRING)spec[2, 2])
    XunitAssert.Equal(2, (INT)spec[2, 4])
    CREATE CURSOR ext_legacy_copy FROM ARRAY spec
    XunitAssert.Equal(2, (INT)FCount())
    XunitAssert.Equal(2, (INT)DbStruct()[2][4])
    RETURN

FUNCTION TestAlterSchemaChanges() AS VOID
    CREATE CURSOR alt_temp (id I, txt C(9))
    INSERT INTO alt_temp VALUES (1, "before")
    ALTER TABLE alt_temp RENAME COLUMN txt TO changed
    GO TOP
    XunitAssert.Equal("before", Trim((STRING)FieldGet(2)))
    XunitAssert.Equal("CHANGED", FieldName(2):ToUpperInvariant())
    ALTER TABLE alt_temp ALTER COLUMN changed NULL
    INSERT INTO alt_temp VALUES (2, .NULL.)
    GO BOTTOM
    XunitAssert.True(IsNull(FieldGet(2)))
    ALTER TABLE alt_temp ALTER COLUMN changed NOT NULL
    GO BOTTOM
    XunitAssert.Equal("", Trim((STRING)FieldGet(2)))
    USE IN alt_temp

    CREATE TABLE alt_names FREE (id I, Error I, Key I, Order I)
    INSERT INTO alt_names (Key, id, Error, Order) VALUES (7, 1, 2, 9)
    ALTER TABLE alt_names RENAME COLUMN Key TO Group
    ALTER TABLE alt_names ADD COLUMN Key I
    ALTER TABLE alt_names ALTER COLUMN Order N(5)
    ALTER TABLE alt_names ALTER COLUMN Key NULL
    ALTER TABLE alt_names DROP COLUMN Error
    GO TOP
    XunitAssert.Equal(4, (INT)FCount())
    XunitAssert.Equal(0, (INT)FieldPos("Error"))
    XunitAssert.Equal(7, (INT)FieldGet(FieldPos("Group")))
    XunitAssert.Equal(9, (INT)FieldGet(FieldPos("Order")))
    XunitAssert.Equal(0, (INT)FieldGet(FieldPos("Key")))
    USE IN alt_names

    VAR path := System.IO.Path.Combine(SetDefault(), "AltSchema.dbc")
    XunitAssert.True(XSharp.RDD.Dbc.Create(path))
    XunitAssert.True(XSharp.RDD.Dbc.Open(path, FALSE, FALSE, FALSE))
    XSharp.RDD.Dbc.Select("AltSchema")
    CREATE TABLE alt_parent (id I, amount I, txt C(10))
    INSERT INTO alt_parent VALUES (1, 0, "first")
    ALTER TABLE alt_parent ALTER COLUMN amount SET DEFAULT 5
    TRY
        ALTER TABLE alt_parent ALTER COLUMN amount SET CHECK amount > 0
        XunitAssert.Fail("Expected validation of existing rows")
    CATCH ex AS Error
        XunitAssert.Equal(1582u, ex:SubCode)
    END TRY
    ALTER TABLE alt_parent ALTER COLUMN amount SET CHECK amount > 0 NOVALIDATE
    INSERT INTO alt_parent (id,txt) VALUES (2,"second")
    GO BOTTOM
    XunitAssert.Equal(5, (INT)FieldGet(2))
    ALTER TABLE alt_parent ALTER COLUMN amount DROP CHECK
    ALTER TABLE alt_parent ALTER COLUMN amount DROP DEFAULT
    ALTER TABLE alt_parent RENAME COLUMN txt TO label
    ALTER TABLE alt_parent SET CHECK id > 0
    TRY
        INSERT INTO alt_parent (id) VALUES (-1)
        XunitAssert.Fail("Expected record CHECK")
    CATCH ex AS Error
        XunitAssert.Equal(1583u, ex:SubCode)
    END TRY
    ALTER TABLE alt_parent DROP CHECK
    ALTER TABLE alt_parent ADD PRIMARY KEY id TAG pk
    ALTER TABLE alt_parent ADD UNIQUE label FOR id > 0 TAG uq
    VAR parent := XSharp.RDD.DbcManager.ActiveDatabase:FindTable("alt_parent")
    XunitAssert.Equal(2, parent:Indexes:Count)
    CREATE TABLE alt_child (pid I)
    ALTER TABLE alt_child ADD FOREIGN KEY pid TAG fk REFERENCES alt_parent TAG pk
    XunitAssert.Single(XSharp.RDD.DbcManager.ActiveDatabase:FindTable("alt_child"):Relations)
    TRY
        ALTER TABLE alt_parent DROP PRIMARY KEY
        XunitAssert.Fail("Expected parent key protection")
    CATCH ex AS Error
        XunitAssert.Equal(1577u, ex:SubCode)
    END TRY
    ALTER TABLE alt_child DROP FOREIGN KEY TAG fk SAVE
    XunitAssert.Equal(1, (INT)OrdCount())
    ALTER TABLE alt_child ADD FOREIGN KEY TAG fk REFERENCES alt_parent TAG pk
    ALTER TABLE alt_child DROP FOREIGN KEY TAG fk
    XunitAssert.Empty(XSharp.RDD.DbcManager.ActiveDatabase:FindTable("alt_child"):Relations)
    TRY
        ALTER TABLE alt_parent RENAME COLUMN label TO otherlabel
        XunitAssert.Fail("Expected indexed column protection")
    CATCH ex AS Error
        XunitAssert.Equal(1531u, ex:SubCode)
    END TRY
    ALTER TABLE alt_parent DROP UNIQUE TAG uq
    ALTER TABLE alt_parent DROP PRIMARY KEY
    XunitAssert.Empty(XSharp.RDD.DbcManager.ActiveDatabase:FindTable("alt_parent"):Indexes)
    DbCloseAll()
    XSharp.RDD.Dbc.Close("AltSchema")
    RETURN

FUNCTION TestAlterInlineConstraints() AS VOID
    FOREACH VAR clause IN <STRING>{"UNIQUE UNIQUE", "PRIMARY KEY UNIQUE", "CHECK id > 0 CHECK id < 5", ;
        "DEFAULT 1 DEFAULT 2", "NULL NOT NULL", "REFERENCES", "REFERENCES t TAG", "CHECK", "DEFAULT", "CHECK id ERROR"}
        VerifyRejectedCreate("CREATE TABLE baddecl (id I " + clause + ")", FALSE)
        TRY
            XSharp.VFP.FoxEmbeddedSQL.ParseSqlAlter("ALTER TABLE baddecl ADD id I " + clause)
            XunitAssert.Fail("Accepted " + clause)
        CATCH ex AS Error
            XunitAssert.Equal(10u, ex:SubCode)
        END TRY
    NEXT
    CREATE TABLE inlinefree FREE (id I)
    INSERT INTO inlinefree VALUES (1)
    ALTER TABLE inlinefree ADD COLUMN code C(8) UNIQUE
    TRY
        ALTER TABLE inlinefree ALTER COLUMN id I REFERENCES inparent
        XunitAssert.Fail("REFERENCES must require a database")
    CATCH ex AS Error
        XunitAssert.Equal(1580u, ex:SubCode)
    END TRY
    TRY
        ALTER TABLE inlinefree ADD COLUMN LongKeyName I UNIQUE
        XunitAssert.Fail("Implicit tag name exceeds ten characters")
    CATCH ex AS Error
        XunitAssert.Equal(1888u, ex:SubCode)
    END TRY
    USE IN inlinefree
    CREATE CURSOR stagedrows (id I, qty I, note M)
    INSERT INTO stagedrows VALUES (1, 4, "first")
    INSERT INTO stagedrows VALUES (2, -1, "second")
    DELETE FROM stagedrows WHERE id = 2
    TRY
        ALTER TABLE stagedrows ADD COLUMN broken I DEFAULT 1 / (2 - id)
        XunitAssert.Fail("Expected failure evaluating a deleted row default")
    CATCH AS Exception
        XunitAssert.Equal(3, (INT)FCount())
        XunitAssert.Equal(2, (INT)RecCount())
    END TRY
    TRY
        ALTER TABLE stagedrows ALTER COLUMN qty I CHECK missingfield > 0 NOVALIDATE
        XunitAssert.Fail("Missing field in a deferred rule")
    CATCH ex AS Error
        XunitAssert.Contains("missingfield", ex:Message:ToLowerInvariant())
    END TRY
    ALTER TABLE stagedrows ALTER COLUMN qty I CHECK qty > 0
    ALTER TABLE stagedrows ADD COLUMN amt I DEFAULT id + LEN("ab") CHECK amt > 2
    ALTER TABLE stagedrows ADD COLUMN seq I AUTOINC NEXTVALUE 17 STEP 3
    ALTER TABLE stagedrows ADD COLUMN opt I NULL DEFAULT .NULL.
    GO TOP
    XunitAssert.Equal(3, (INT)FieldGet(4))
    XunitAssert.Equal(0, (INT)FieldGet(5))
    XunitAssert.True(IsNull(FieldGet(6)))
    DbGoTo(2)
    XunitAssert.True(Deleted())
    XunitAssert.Equal(4, (INT)FieldGet(4))
    XunitAssert.Equal("second", (STRING)FieldGet(3))
    TRY
        ALTER TABLE stagedrows ADD COLUMN bad I DEFAULT 1 UNIQUE NOVALIDATE
        XunitAssert.Fail("Deleted keys must participate")
    CATCH ex AS Error
        XunitAssert.Equal(1884u, ex:SubCode)
    END TRY
    XunitAssert.Equal(6, (INT)FCount())
    TRY
        ALTER TABLE stagedrows ADD COLUMN bad I CHECK bad > 0 ERROR "too small"
        XunitAssert.Fail("Expected field validation")
    CATCH ex AS Error
        XunitAssert.Equal(1582u, ex:SubCode)
        XunitAssert.Contains("too small", ex:Message)
    END TRY
    INDEX ON qty TAG id FOR qty > 0
    ALTER TABLE stagedrows ALTER COLUMN id I UNIQUE
    ALTER TABLE stagedrows ALTER COLUMN id I UNIQUE
    XunitAssert.Equal(1, (INT)OrdCount())
    TRY
        ALTER TABLE stagedrows ALTER COLUMN id I CHECK id > 10
        XunitAssert.Fail("Expected inline validation")
    CATCH ex AS Error
        XunitAssert.Equal(1582u, ex:SubCode)
    END TRY
    TRY
        ALTER TABLE stagedrows SET CHECK qty < 0
        XunitAssert.Fail("Expected record validation")
    CATCH ex AS Error
        XunitAssert.Equal(1583u, ex:SubCode)
    END TRY
    ALTER TABLE stagedrows ALTER COLUMN qty SET DEFAULT 5
    ALTER TABLE stagedrows SET CHECK id > 1 NOVALIDATE
    INSERT INTO stagedrows (id) VALUES (3)
    DbGoTo(RecCount())
    XunitAssert.Equal(17, (INT)FieldGet(5))
    XunitAssert.Equal(5, (INT)FieldGet(2))
    TRY
        INSERT INTO stagedrows (id,amt) VALUES (0,3)
        XunitAssert.Fail("Expected record validation")
    CATCH ex AS Error
        XunitAssert.Equal(1583u, ex:SubCode)
    END TRY
    ALTER TABLE stagedrows ALTER COLUMN qty I
    INSERT INTO stagedrows (id) VALUES (4)
    DbGoTo(RecCount())
    XunitAssert.Equal(0, (INT)FieldGet(2))
    TRY
        INSERT INTO stagedrows (id) VALUES (4)
        XunitAssert.Fail("Candidate lost after reconstruction")
    CATCH ex AS Error
        XunitAssert.Equal(1884u, ex:SubCode)
    END TRY
    RETURN

FUNCTION TestAlterConstraintRegistration() AS VOID
    VAR path := System.IO.Path.Combine(SetDefault(), "inline.dbc")
    XunitAssert.True(XSharp.RDD.Dbc.Create(path))
    XunitAssert.True(XSharp.RDD.Dbc.Open(path, FALSE, FALSE, FALSE))
    XSharp.RDD.Dbc.Select("inline")
    CREATE TABLE inparent (id I, other I)
    INSERT INTO inparent VALUES (1, 2)
    ALTER TABLE inparent ALTER COLUMN id I PRIMARY KEY
    INDEX ON other TAG ordinary
    CREATE TABLE inkids (id I, note M)
    INSERT INTO inkids VALUES (7, "memo")
    TRY
        ALTER TABLE inkids ADD COLUMN bad I REFERENCES inparent TAG ordinary
        XunitAssert.Fail("Ordinary parent tag")
    CATCH ex AS Error
        XunitAssert.Equal(1882u, ex:SubCode)
    END TRY
    ALTER TABLE inkids ADD COLUMN pid I DEFAULT id CHECK pid > 0 UNIQUE REFERENCES inparent
    ALTER TABLE inkids ALTER COLUMN id I PRIMARY KEY REFERENCES inparent TAG id
    ALTER TABLE inkids ADD COLUMN sibling I REFERENCES inkids TAG id
    ALTER TABLE inkids DROP FOREIGN KEY TAG id
    ALTER TABLE inkids ADD FOREIGN KEY TAG id REFERENCES inparent TAG id
    TRY
        ALTER TABLE inparent ALTER COLUMN id C(10)
        XunitAssert.Fail("Cannot change referenced key type")
    CATCH ex AS Error
        XunitAssert.Equal(1577u, ex:SubCode)
    END TRY
    TRY
        ALTER TABLE inparent ALTER COLUMN id I UNIQUE
        XunitAssert.Fail("Cannot replace referenced parent tag")
    CATCH ex AS Error
        XunitAssert.Equal(1577u, ex:SubCode)
    END TRY
    TRY
        ALTER TABLE inkids ADD COLUMN bad I PRIMARY KEY
        XunitAssert.Fail("Second primary key")
    CATCH ex AS Error
        XunitAssert.Equal(1883u, ex:SubCode)
    END TRY
    DbCloseAll()
    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", "inkids.dbf", "inkids", FALSE, FALSE))
    VAR table := XSharp.RDD.DbcManager.ActiveDatabase:FindTable("inkids")
    XunitAssert.Equal(3, table:Relations:Count)
    XunitAssert.Equal(2, table:Indexes:Count)
    GO TOP
    XunitAssert.Equal(7, (INT)FieldGet(3))
    TRY
        INSERT INTO inkids (id,pid) VALUES (8,7)
        XunitAssert.Fail("Expected persisted candidate")
    CATCH ex AS Error
        XunitAssert.Equal(1884u, ex:SubCode)
    END TRY
    ALTER TABLE inkids DROP FOREIGN KEY TAG pid
    XunitAssert.Equal(3, (INT)OrdCount())
    ALTER TABLE inkids ALTER COLUMN pid I
    INSERT INTO inkids (id) VALUES (9)
    DbGoTo(RecCount())
    XunitAssert.Equal(0, (INT)FieldGet(3))
    DbCloseAll()
    XSharp.RDD.Dbc.Close("inline")
    RETURN
