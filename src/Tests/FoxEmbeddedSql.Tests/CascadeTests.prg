USING System
USING XSharp.RDD
USING XSharp.RDD.Support

#include "FoxProSql.xh"

FUNCTION CreateRiCatalog() AS VOID
    VAR path := System.IO.Path.Combine(SetDefault(), "cascade_catalog.dbc")
    Xunit.Assert.True(Dbc.Create(path))
    Xunit.Assert.True(Dbc.Open(path, FALSE, FALSE, FALSE))
    Dbc.Select("cascade_catalog")
    RETURN

FUNCTION EnableRiTable(name AS STRING, shared := FALSE AS LOGIC) AS VOID
    VAR table := DbcManager.ActiveDatabase:FindTable(name)
    VAR path := (STRING)DbInfo(DBI_FULLPATH)
    DbCloseArea()
    table:Properties:Add(DatabasePropertyType.InsertTrigger, "__ri_insert_" + name + "()")
    table:Properties:Add(DatabasePropertyType.UpdateTrigger, "__ri_update_" + name + "()")
    table:Properties:Add(DatabasePropertyType.DeleteTrigger, "__ri_delete_" + name + "()")
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", path, name, shared, FALSE))
    RETURN

FUNCTION TestRiCascade() AS VOID
    CreateRiCatalog()
    CREATE TABLE rp (id I PRIMARY KEY, label C(10))
    INSERT INTO rp VALUES (1, "original")
    INSERT INTO rp VALUES (2, "other")
    CREATE TABLE rc (pid I REFERENCES rp, seq I, CHECK pid <> 5 OR seq <> 2)
    INSERT INTO rc VALUES (1, 1)
    INSERT INTO rc VALUES (1, 2)
    INSERT INTO rc VALUES (1, 3)
    INSERT INTO rc VALUES (2, 4)
    DELETE FROM rc WHERE seq = 3
    DbcManager.ActiveDatabase:FindTable("rc"):Relations[0]:RIInfo := "CCR"
    EnableRiTable("rc")
    GO 4
    SELECT rp
    EnableRiTable("rp")
    UPDATE rp SET id = 3 WHERE id = 1
    Xunit.Assert.Equal(1, (INT)_TALLY)
    SELECT rc
    Xunit.Assert.Equal(4, (INT)RecNo())
    GO 1
    Xunit.Assert.Equal(3, (INT)FieldGet(1))
    GO 2
    Xunit.Assert.Equal(3, (INT)FieldGet(1))
    GO 3
    Xunit.Assert.True(Deleted())
    Xunit.Assert.Equal(1, (INT)FieldGet(1))
    GO 4
    Xunit.Assert.Equal(2, (INT)FieldGet(1))
    SELECT rp
    GO 1
    Xunit.Assert.False(RuntimeState.Workareas:CurrentWorkarea:PutValue(1, 5))
    RuntimeState.LastRddError := NULL
    Xunit.Assert.Equal(3, (INT)FieldGet(1))
    BEGIN TRANSACTION
    UPDATE rp SET id = 4 WHERE id = 3
    GO 1
    Xunit.Assert.False(RuntimeState.Workareas:CurrentWorkarea:PutValue(1, 5))
    RuntimeState.LastRddError := NULL
    SELECT rc
    GO 1
    Xunit.Assert.Equal(4, (INT)FieldGet(1))
    ROLLBACK
    GO 1
    Xunit.Assert.Equal(3, (INT)FieldGet(1))
    VAR childPath := (STRING)DbInfo(DBI_FULLPATH)
    USE IN rc
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", childPath, "rc", TRUE, TRUE))
    SELECT rp
    GO 1
    Xunit.Assert.False(RuntimeState.Workareas:CurrentWorkarea:Delete())
    RuntimeState.LastRddError := NULL
    Xunit.Assert.False(Deleted())
    USE IN rc
    DELETE FROM rp WHERE id = 3
    Xunit.Assert.False(Used("rc"))
    Xunit.Assert.True(DbUseArea(TRUE, "DBFVFP", childPath, "rc", FALSE, FALSE))
    GO 1
    Xunit.Assert.True(Deleted())
    GO 2
    Xunit.Assert.True(Deleted())
    GO 4
    Xunit.Assert.False(Deleted())
    RETURN

FUNCTION TestRiExpression() AS VOID
    CreateRiCatalog()
    CREATE TABLE rp (id C(6) PRIMARY KEY)
    INSERT INTO rp VALUES ("US0001")
    CREATE TABLE rc (region C(2), code C(4), pid C(6) REFERENCES rp)
    INDEX ON UPPER(region) + code TAG compound
    INSERT INTO rc VALUES ("us", "0001", "")
    VAR relation := DbcManager.ActiveDatabase:FindTable("rc"):Relations[0]
    relation:Properties:Add(DatabasePropertyType.RelatedChild, "compound")
    relation:RIInfo := "CCR"
    EnableRiTable("rc")
    SELECT rp
    EnableRiTable("rp")
    UPDATE rp SET id = "FR1234" WHERE id = "US0001"
    SELECT rc
    GO 1
    Xunit.Assert.Equal("FR", (STRING)FieldGet(1))
    Xunit.Assert.Equal("1234", (STRING)FieldGet(2))
    Xunit.Assert.False(RuntimeState.Workareas:CurrentWorkarea:PutValue(2, "9999"))
    RuntimeState.LastRddError := NULL
    SELECT rp
    GO 1
    Xunit.Assert.False(RuntimeState.Workareas:CurrentWorkarea:PutValue(1, "uk2222"))
    RuntimeState.LastRddError := NULL
    DELETE FROM rp WHERE id = "FR1234"
    SELECT rc
    GO 1
    Xunit.Assert.True(Deleted())
    RETURN

FUNCTION TestRiSelf() AS VOID
    CreateRiCatalog()
    CREATE TABLE placeholder (id I PRIMARY KEY)
    CREATE TABLE nodes (id I PRIMARY KEY, pid I REFERENCES placeholder)
    VAR relation := DbcManager.ActiveDatabase:FindTable("nodes"):Relations[0]
    relation:Properties:Add(DatabasePropertyType.RelatedTable, "nodes")
    relation:RIInfo := "CCR"
    EnableRiTable("nodes")
    INSERT INTO nodes VALUES (1, 1)
    INSERT INTO nodes VALUES (2, 1)
    INSERT INTO nodes VALUES (3, 2)
    UPDATE nodes SET id = 4 WHERE id = 1
    GO 1
    Xunit.Assert.Equal(4, (INT)FieldGet(2))
    GO 2
    Xunit.Assert.Equal(4, (INT)FieldGet(2))
    UPDATE nodes SET pid = 3 WHERE id = 4
    DELETE FROM nodes WHERE id = 4
    FOR VAR n := 1 TO 3
        DbGoTo(n)
        Xunit.Assert.True(Deleted())
    NEXT
    RETURN

FUNCTION TestRiConversions() AS VOID
    CreateRiCatalog()
    CREATE TABLE rp (id C(12) PRIMARY KEY)
    INSERT INTO rp VALUES ("  1220240301")
    CREATE TABLE rc (qty I, stamp D, pid C(12) REFERENCES rp)
    INSERT INTO rc VALUES (12, SToD("20240301"), "")
    INDEX ON STR(qty,4) + DTOS(stamp) TAG converted
    VAR relation := DbcManager.ActiveDatabase:FindTable("rc"):Relations[0]
    relation:Properties:Add(DatabasePropertyType.RelatedChild, "converted")
    relation:RIInfo := "CCR"
    EnableRiTable("rc")
    SELECT rp
    EnableRiTable("rp")
    UPDATE rp SET id = "  4220251231"
    SELECT rc
    GO 1
    Xunit.Assert.Equal(42, (INT)FieldGet(1))
    Xunit.Assert.Equal("20251231", DToS(FieldGet(2)))
    SELECT rp
    GO 1
    Xunit.Assert.False(RuntimeState.Workareas:CurrentWorkarea:PutValue(1, "oops20251231"))
    RuntimeState.LastRddError := NULL
    SELECT rc
    GO 1
    Xunit.Assert.Equal(42, (INT)FieldGet(1))
    RETURN

FUNCTION CreateRiChain() AS VOID
    CreateRiCatalog()
    CREATE TABLE rp (id I PRIMARY KEY)
    INSERT INTO rp VALUES (1)
    CREATE TABLE rc (id I PRIMARY KEY, refid I REFERENCES rp)
    INSERT INTO rc VALUES (1, 1)
    CREATE TABLE leaf (pid I NULL REFERENCES rc, notes M)
    INSERT INTO leaf VALUES (1, "keep")
    INSERT INTO leaf VALUES (.NULL., "null")
    VAR db := DbcManager.ActiveDatabase
    VAR first := db:FindTable("rc"):Relations[0]
    first:Properties:Add(DatabasePropertyType.RelatedChild, "id")
    first:RIInfo := "CCR"
    VAR second := db:FindTable("leaf"):Relations[0]
    second:RIInfo := "CCR"
    EnableRiTable("leaf", TRUE)
    SELECT rc
    EnableRiTable("rc", TRUE)
    SELECT rp
    EnableRiTable("rp", TRUE)
    RETURN

FUNCTION TestRiChain() AS VOID
    CreateRiChain()
    VAR second := DbcManager.ActiveDatabase:FindTable("leaf"):Relations[0]
    BEGIN TRANSACTION
    BEGIN TRANSACTION
    UPDATE rp SET id = 2 WHERE id = 1
    END TRANSACTION
    SELECT leaf
    GO 1
    Xunit.Assert.Equal(2, (INT)FieldGet(1))
    END TRANSACTION
    GO 2
    Xunit.Assert.True(IsNull(FieldGet(1)))
    SELECT rc
    GO 1
    Xunit.Assert.Equal(2, (INT)FieldGet(1))
    second:RIInfo := "CRR"
    TRY
        DELETE FROM rp WHERE id = 2
        Xunit.Assert.True(FALSE, "Expected downstream restriction")
    CATCH ex AS Error
        Xunit.Assert.Contains("restrict", ex:Message)
    END TRY
    SELECT rp
    GO 1
    Xunit.Assert.False(Deleted())
    SELECT rc
    GO 1
    Xunit.Assert.False(Deleted())
    second:RIInfo := "CCR"
    DELETE FROM rp WHERE id = 2
    SELECT leaf
    GO 1
    Xunit.Assert.True(Deleted())
    Xunit.Assert.Equal("keep", (STRING)FieldGet(2))
    GO 2
    Xunit.Assert.False(Deleted())
    RETURN

FUNCTION TestRiParentExpression() AS VOID
    CreateRiCatalog()
    CREATE TABLE rp (id I PRIMARY KEY, code C(5))
    VAR info := DbOrderCreateInfo{}
    info:BagName := System.IO.Path.ChangeExtension((STRING)DbInfo(DBI_FULLPATH), ".cdx")
    info:Order := "normalized"
    info:Expression := "UPPER(code)"
    info:Candidate := TRUE
    Xunit.Assert.True(RuntimeState.Workareas:CurrentWorkarea:OrderCreate(info))
    INSERT INTO rp VALUES (1, "abc")
    CREATE TABLE rc (pid C(5), parentid I REFERENCES rp)
    INDEX ON pid TAG actual
    VAR relation := DbcManager.ActiveDatabase:FindTable("rc"):Relations[0]
    relation:Properties:Add(DatabasePropertyType.RelatedChild, "actual")
    relation:Properties:Add(DatabasePropertyType.RelatedTag, "normalized")
    DbcManager.ActiveDatabase:FindTable("rp"):Properties:Add(DatabasePropertyType.PrimaryKey, "normalized")
    relation:RIInfo := "CCR"
    EnableRiTable("rc")
    SELECT rp
    EnableRiTable("rp")
    Xunit.Assert.True((LOGIC)DbOrderInfo(XSharp.RDD.Enums.DbOrder_Info.DBOI_CANDIDATE, NIL, "normalized"))
    INSERT INTO rc VALUES ("ABC", 0)
    UPDATE rp SET code = "AbC"
    UPDATE rp SET code = "xyz"
    SELECT rc
    GO 1
    Xunit.Assert.Equal("XYZ", ((STRING)FieldGet(1)):TrimEnd())
    relation:RIInfo := "RRR"
    SELECT rp
    GO 1
    Xunit.Assert.False(RuntimeState.Workareas:CurrentWorkarea:PutValue(2, "bad"))
    RuntimeState.LastRddError := NULL
    Xunit.Assert.False(RuntimeState.Workareas:CurrentWorkarea:Delete())
    RuntimeState.LastRddError := NULL
    RETURN

FUNCTION TestRiInvalid() AS VOID
    CreateRiCatalog()
    CREATE TABLE rp (id C(3) PRIMARY KEY)
    INSERT INTO rp VALUES ("ABC")
    CREATE TABLE rc (code C(5), pid C(3) REFERENCES rp)
    INDEX ON LEFT(code,3) TAG prefixkey
    INSERT INTO rc VALUES ("ABC12", "")
    VAR relation := DbcManager.ActiveDatabase:FindTable("rc"):Relations[0]
    relation:Properties:Add(DatabasePropertyType.RelatedChild, "prefixkey")
    relation:RIInfo := "CCR"
    EnableRiTable("rc")
    SELECT rp
    EnableRiTable("rp")
    GO 1
    VAR parent := RuntimeState.Workareas:CurrentWorkarea
    Xunit.Assert.False(parent:PutValue(1, "XYZ"))
    RuntimeState.LastRddError := NULL
    Xunit.Assert.Equal("ABC", (STRING)FieldGet(1))
    relation:RIInfo := "XCR"
    Xunit.Assert.False(parent:PutValue(1, "XYZ"))
    RuntimeState.LastRddError := NULL
    relation:RIInfo := "CCR"
    DELETE FROM rp WHERE id = "ABC"
    SELECT rc
    GO 1
    Xunit.Assert.True(Deleted())
    Xunit.Assert.Equal("ABC12", (STRING)FieldGet(1))
    RETURN

FUNCTION TestRiMultiple() AS VOID
    CreateRiCatalog()
    CREATE TABLE rp (id I PRIMARY KEY)
    INSERT INTO rp VALUES (1)
    CREATE TABLE rc (pid I REFERENCES rp, otherid I REFERENCES rp, CHECK pid = otherid)
    INSERT INTO rc VALUES (1, 1)
    VAR table := DbcManager.ActiveDatabase:FindTable("rc")
    FOREACH VAR relation IN table:Relations
        relation:RIInfo := "CCR"
    NEXT
    EnableRiTable("rc")
    SELECT rp
    EnableRiTable("rp")
    UPDATE rp SET id = 2 WHERE id = 1
    SELECT rc
    GO 1
    Xunit.Assert.Equal(2, (INT)FieldGet(1))
    Xunit.Assert.Equal(2, (INT)FieldGet(2))
    DELETE FROM rp WHERE id = 2
    SELECT rc
    GO 1
    Xunit.Assert.True(Deleted())
    RETURN

FUNCTION TestRiTemporal() AS VOID
    CreateRiCatalog()
    VAR first := System.DateTime{2024, 3, 1, 10, 15, 20}
    VAR second := System.DateTime{2025, 5, 2, 11, 12, 13}
    VAR oldKey := TToC(first)
    VAR newKey := TToC(second)
    CREATE TABLE rp (id C(30) PRIMARY KEY)
    INSERT INTO rp VALUES (oldKey)
    CREATE TABLE rc (stamp T, pid C(30) REFERENCES rp)
    INSERT INTO rc VALUES (first, "")
    INDEX ON TTOC(stamp) TAG stampkey
    VAR relation := DbcManager.ActiveDatabase:FindTable("rc"):Relations[0]
    relation:Properties:Add(DatabasePropertyType.RelatedChild, "stampkey")
    relation:RIInfo := "CCR"
    EnableRiTable("rc")
    SELECT rp
    EnableRiTable("rp")
    GO 1
    Xunit.Assert.True(RuntimeState.Workareas:CurrentWorkarea:PutValue(1, newKey))
    SELECT rc
    GO 1
    Xunit.Assert.Equal(second, (System.DateTime)FieldGet(1))
    RETURN

FUNCTION TestRiCandidateFailure() AS VOID
    CreateRiCatalog()
    CREATE TABLE rp (id I PRIMARY KEY)
    INSERT INTO rp VALUES (1)
    CREATE TABLE rc (pid I, FOREIGN KEY pid TAG childkey NODUP REFERENCES rp)
    INSERT INTO rc VALUES (1)
    INSERT INTO rc VALUES (2)
    DbcManager.ActiveDatabase:FindTable("rc"):Relations[0]:RIInfo := "CCI"
    EnableRiTable("rc")
    SELECT rp
    EnableRiTable("rp")
    GO 1
    Xunit.Assert.False(RuntimeState.Workareas:CurrentWorkarea:PutValue(1, 2))
    RuntimeState.LastRddError := NULL
    Xunit.Assert.Equal(1, (INT)FieldGet(1))
    SELECT rc
    GO 1
    Xunit.Assert.Equal(1, (INT)FieldGet(1))
    UPDATE rp SET id = 3 WHERE id = 1
    SELECT rc
    GO 1
    Xunit.Assert.Equal(3, (INT)FieldGet(1))
    GO 2
    Xunit.Assert.Equal(2, (INT)FieldGet(1))
    RETURN
