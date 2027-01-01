USING System
USING System.IO
USING Xunit
USING XSharp
USING XSharp.RDD

BEGIN NAMESPACE XSharp.EmbeddedSql.DialectTests

FUNCTION CheckCursorDefinitions() AS VOID
    DbRuleEvaluation.CompilePredicate := NULL
    LOCAL target := "scratch" AS STRING
    #xtranslate qty stockQuantity => qty I
    CREATE CURSOR (target) CODEPAGE = 850 (qty stockQuantity, note C(10) NULL)
    Assert.True(Used(target))
    Assert.Equal("DBFVFP", RuntimeState.Workareas:CurrentWorkarea:Driver)
    Assert.Equal(850, (INT)DbInfo(DBI_CODEPAGE))
    Assert.Null(DbRuleEvaluation.CompilePredicate)
    INSERT INTO scratch VALUES (5, NIL)
    Assert.ThrowsAny<Exception>({ =>
        DROP TABLE scratch
    })
    ALTER TABLE scratch ADD COLUMN extra I DEFAULT 2
    DbGoTop()
    Assert.Equal(5, (INT)FieldGet(1))
    Assert.Equal(2, (INT)FieldGet(3))
    ALTER TABLE scratch SET CHECK qty > 0
    Assert.NotNull(DbRuleEvaluation.CompilePredicate)
    Assert.ThrowsAny<Exception>({ =>
        UPDATE scratch SET qty = -1
    })
    DbGoTop()
    Assert.Equal(5, (INT)FieldGet(1))
    DbRuleEvaluation.CompilePredicate := NULL
    CREATE CURSOR scratch (id I AUTOINC NEXTVALUE 2^3 + 2 STEP 2**1, amount I CHECK amount > 0, long_field_name C(8))
    Assert.NotNull(DbRuleEvaluation.CompilePredicate)
    Assert.Equal(0, (INT)RecCount())
    INSERT INTO scratch (amount, long_field_name) VALUES (10, "new")
    Assert.Equal(10, (INT)FieldGet(1))
    Assert.ThrowsAny<Exception>({ =>
        INSERT INTO scratch (amount) VALUES (0)
    })
    Assert.ThrowsAny<Exception>({ =>
        CREATE CURSOR scratch (x I CHECK missing > 0)
    })
    Assert.Equal(1, (INT)RecCount())
    SELECT * FROM scratch INTO CURSOR frozen
    Assert.ThrowsAny<Exception>({ =>
        CREATE CURSOR frozen (id I)
    })
    Assert.ThrowsAny<Exception>({ =>
        ALTER TABLE frozen ADD COLUMN bad I
    })
    Assert.Equal(3, (INT)FCount())
    LOCAL hook := { expression => { => (OBJECT)TRUE } } AS Func<STRING, Func<OBJECT>>
    DbRuleEvaluation.CompilePredicate := hook
    CREATE CURSOR custom_rule (id I CHECK id > 0)
    Assert.Same(hook, DbRuleEvaluation.CompilePredicate)
    RETURN

FUNCTION CheckArrayDefinitions() AS VOID
    LOCAL layout := {{"id", "I", 4, 0}, {"label", "C", 10, 0, "long_field_name"}, ;
        {"score", "N", 8, 2, "score", 2}} AS ARRAY
    CREATE CURSOR source_rows FROM ARRAY layout
    Assert.Equal((INT)ALen(layout), (INT)FCount())
    INSERT INTO source_rows (id, long_field_name, score) VALUES (1, "test", NIL)
    LOCAL schema := DbStruct() AS ARRAY
    CREATE CURSOR copy_rows FROM ARRAY schema
    Assert.Equal((INT)ALen(schema), (INT)FCount())
    INSERT INTO copy_rows SELECT * FROM source_rows
    Assert.Equal(1, RuntimeState.Tally)
    Assert.Equal("test", AllTrim((STRING)FieldGet(2)))
    Assert.Same(DBNull.Value, RuntimeState.Workareas:CurrentWorkarea:GetValue(3))
    LOCAL output := {} AS ARRAY
    SELECT score FROM copy_rows INTO ARRAY output
    Assert.True(output[1]:IsNull)
    CREATE TABLE free_rows FREE FROM ARRAY schema
    Assert.Equal(3, (INT)FCount())
    DROP TABLE free_rows
    BadSchema({})
    BadSchema({"id", "I", 4, 0})
    BadSchema({{"id", "I", 4}})
    BadSchema({{"id", "I", 4, 0, TRUE}})
    BadSchema({{"id", "I", 4, 0, "id", -1}})
    BadSchema({{"id", "C", 256, 0}})
    BadSchema({{"id", "C", 10, 0, "title"}, {"num", "I", 4, 0, "TITLE"}})
    BadSchema({{"id", "I", 4, 0, "id", 1}})
    BadSchema({{"id", "C", 8, 0, "id", 8}})
    BadSchema({{"id", "C", 8, 0, "id", 0, 0}})
    BadSchema({{"id", "C:X", 8, 0}})
    BadSchema({{"id", "I", 4, 0}, {"ID", "N", 8, 0}})
    RETURN

FUNCTION BadSchema(definition AS ARRAY) AS VOID
    TRY
        CREATE CURSOR malformed FROM ARRAY definition
        Assert.Fail("Invalid column definition was accepted")
    CATCH ex AS Error
        Assert.NotEmpty(ex:Message)
        Assert.False(Used("malformed"))
    END TRY
    RETURN

FUNCTION CheckTableDestinations() AS VOID
    SetSafety(FALSE)
    Assert.ThrowsAny<Exception>({ =>
        CREATE TABLE invalid_table (id I PRIMARY KEY)
    })
    Assert.ThrowsAny<Exception>({ =>
        CREATE TABLE invalid_table (id I CHECK id > 0)
    })
    Assert.ThrowsAny<Exception>({ =>
        CREATE TABLE invalid_table (id I DEFAULT 5)
    })
    Assert.ThrowsAny<Exception>({ =>
        CREATE TABLE invalid_table NAME catalog_name (id I)
    })
    Assert.False(File.Exists(System.IO.Path.Combine(SetDefault(), "invalid_table.dbf")))
    CREATE TABLE orders (id I UNIQUE, note M)
    Assert.Equal("DBFVFP", RuntimeState.Workareas:CurrentWorkarea:Driver)
    INSERT INTO orders VALUES (1, "original")
    Assert.ThrowsAny<Exception>({ =>
        INSERT INTO orders VALUES (1, "duplicate")
    })
    Assert.ThrowsAny<Exception>({ =>
        CREATE CURSOR orders (other I)
    })
    Assert.ThrowsAny<Exception>({ =>
        CREATE TABLE orders FREE (other I)
    })
    Assert.False(SetSafety())
    Assert.Equal("ORDERS", Alias():ToUpperInvariant())
    VAR original := RuntimeState.Workareas:CurrentWorkarea
    Assert.ThrowsAny<Exception>({ =>
        ALTER TABLE orders ADD COLUMN bad I DEFAULT 1
    })
    Assert.Same(original, RuntimeState.Workareas:CurrentWorkarea)
    Assert.ThrowsAny<Exception>({ =>
        SELECT id FROM orders INTO TABLE invalid_table DATABASE missing
    })
    Assert.Same(original, RuntimeState.Workareas:CurrentWorkarea)
    ALTER TABLE orders ADD COLUMN qty I
    UPDATE orders SET qty = 4 WHERE id = 1
    SELECT * FROM orders INTO TABLE archive
    Assert.Equal(1, RuntimeState.Tally)
    Assert.Equal("ARCHIVE", Alias():ToUpperInvariant())
    Assert.Equal(4, (INT)FieldGet(3))
    Assert.Equal("original", (STRING)FieldGet(2))
    DbCloseArea()
    Assert.ThrowsAny<Exception>({ =>
        DROP TABLE archive
    })
    Assert.ThrowsAny<Exception>({ =>
        ALTER TABLE archive ADD COLUMN bad I
    })
    SELECT orders
    Assert.ThrowsAny<Exception>({ =>
        SELECT id FROM orders INTO TABLE archive
    })
    Assert.Equal("ORDERS", Alias():ToUpperInvariant())
    Assert.Equal(1, RuntimeState.Tally)
    Assert.ThrowsAny<Exception>({ =>
        CREATE TABLE archive (bad I)
    })
    Assert.True(DbUseArea(TRUE, "DBFVFP", System.IO.Path.Combine(SetDefault(), "archive.dbf"), "saved", FALSE, FALSE))
    Assert.Equal(3, (INT)FCount())
    DROP TABLE saved
    Assert.False(File.Exists(System.IO.Path.Combine(SetDefault(), "archive.dbf")))
    SELECT id FROM orders WHERE id > 5 INTO DBF empty_rows
    Assert.Equal(0, RuntimeState.Tally)
    DROP TABLE empty_rows
    LOCAL target := "orders" AS STRING
    Assert.True(Used(target))
    DROP TABLE (target)
    FOREACH VAR ext IN <STRING>{"dbf", "cdx", "fpt"}
        Assert.False(File.Exists(System.IO.Path.Combine(SetDefault(), "orders." + ext)))
    NEXT
    RETURN

FUNCTION CheckProtectedTables(path AS STRING) AS VOID
    Assert.True(DbCreate(path, {{"id", "N", 8, 0}}, "DBFVFP", TRUE, "guarded"))
    INSERT INTO guarded VALUES (1)
    DbCloseArea()
    Assert.True(DbUseArea(TRUE, "DBFVFP", path, "guarded", TRUE, FALSE))
    Assert.True(DbUseArea(TRUE, "DBFVFP", path, "second", TRUE, FALSE))
    CheckRejectedChanges()
    Assert.True(Used("second"))
    DbCloseArea()
    SELECT guarded
    DbGoTop()
    Assert.True((LOGIC)DbRLock())
    CheckRejectedChanges()
    Assert.Equal(1, (INT)ALen(DbRLockList()))
    Assert.True(DbUnlock())
    Assert.True(FLock())
    CheckRejectedChanges()
    Assert.True((LOGIC)DbInfo(DBI_ISFLOCK))
    Assert.True(DbUnlock())
    VAR header := (IVfpHeaderLock)RuntimeState.Workareas:CurrentWorkarea
    Assert.True(header:SetExplicitHeaderLock(TRUE))
    CheckRejectedChanges()
    Assert.True(header:HasExplicitHeaderLock)
    Assert.True(header:SetExplicitHeaderLock(FALSE))
    DbCloseArea()
    Assert.True(DbUseArea(TRUE, "DBFVFP", path, "guarded", TRUE, TRUE))
    CheckRejectedChanges()
    DbCloseArea()
    VAR legacy := System.IO.Path.Combine(SetDefault(), "legacy.dbf")
    Assert.True(DbCreate(legacy, {{"id", "N", 8, 0}}, "DBF", TRUE, "guarded"))
    CheckRejectedChanges()
    DbCloseArea()
    Assert.True(DbUseArea(TRUE, "DBFVFP", legacy, "guarded", FALSE, FALSE))
    CheckRejectedChanges()
    VAR companion := System.IO.Path.Combine(SetDefault(), "orphan.fpt")
    File.WriteAllText(companion, "keep")
    Assert.ThrowsAny<Exception>({ =>
        CREATE TABLE orphan (id I)
    })
    Assert.Equal("keep", File.ReadAllText(companion))
    Assert.ThrowsAny<Exception>({ =>
        CREATE TABLE guarded (other I)
    })
    Assert.ThrowsAny<Exception>({ =>
        SELECT id FROM guarded INTO TABLE guarded
    })
    Assert.False(File.Exists(System.IO.Path.Combine(SetDefault(), "guarded.dbf")))
    RETURN

FUNCTION CheckRejectedChanges() AS VOID
    VAR before := RuntimeState.Workareas:CurrentWorkarea
    Assert.ThrowsAny<Exception>({ =>
        ALTER TABLE guarded ADD COLUMN extra I
    })
    Assert.ThrowsAny<Exception>({ =>
        DROP TABLE guarded
    })
    Assert.True(Used("guarded"))
    Assert.Same(before, RuntimeState.Workareas:CurrentWorkarea)
    RETURN

END NAMESPACE
