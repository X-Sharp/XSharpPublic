USING System
USING Xunit
USING XSharp

BEGIN NAMESPACE XSharp.EmbeddedSql.DialectTests

PUBLIC CLASS StockItem
    PUBLIC PROPERTY Id AS INT AUTO
    PUBLIC PROPERTY Label AS STRING AUTO
    PUBLIC PROPERTY Unmapped AS INT GET 42
END CLASS

FUNCTION CheckArrayAndNamedRows(path AS STRING, driver AS STRING) AS VOID
    CreateWriteTable(path, driver)
    LOCAL dest := "stock" AS STRING
    LOCAL flat := {1, 10, "one", 99} AS ARRAY
    LOCAL rows := {{2, 20, "two"}, {3, 30}} AS ARRAY
    INSERT INTO (dest) FROM ARRAY flat
    Assert.Equal(1, RuntimeState.Tally)
    INSERT INTO stock FROM ARRAY rows
    Assert.Equal(2, RuntimeState.Tally)
    VAR item := StockItem{}{Id := 4, Label := "four"}
    INSERT INTO stock FROM NAME item
    Assert.Equal(2, RuntimeState.Tally)
    InsertLocals(5, 50, "five")
    Assert.Equal(2, RuntimeState.Tally)
    Assert.Equal(5, (INT)RecCount())
    Assert.True(Used(dest))
    DbGoTo(4)
    Assert.Equal(0, (INT)FieldGet(2))
    Assert.Equal("four", AllTrim((STRING)FieldGet(3)))
    DbGoTo(5)
    Assert.Equal(5, (INT)FieldGet(1))
    Assert.Equal(50, (INT)FieldGet(2))
    Assert.Equal("five", AllTrim((STRING)FieldGet(3)))

    LOCAL ids := {99} AS ARRAY
    VAR original := ids
    SELECT id FROM stock ORDER BY id INTO ARRAY ids
    Assert.Same(original, ids)
    Assert.Equal(5, RuntimeState.Tally)
    Assert.Equal(5, (INT)ALen(ids))
    Assert.Equal(5, (INT)ids[5])
    Assert.Equal("STOCK", Alias():ToUpperInvariant())
    LOCAL pairs := NULL_ARRAY AS ARRAY
    SELECT id, qty FROM stock WHERE id < 3 ORDER BY id INTO ARRAY pairs
    Assert.Equal(2, (INT)ALen(pairs))
    Assert.Equal(20, (INT)pairs[2, 2])
    INSERT INTO stock FROM ARRAY pairs
    Assert.Equal(2, RuntimeState.Tally)
    Assert.Equal(7, (INT)RecCount())
    SELECT id FROM stock WHERE id > 50 INTO ARRAY ids
    Assert.Equal(0, RuntimeState.Tally)
    Assert.Same(original, ids)
    Assert.Equal(5, (INT)ALen(ids))
    SELECT id FROM stock WHERE id > 50 INTO ARRAY nonexistent
    Assert.False(XSharp.MemVar.TryGet("nonexistent", OUT VAR _))
    SELECT id FROM stock WHERE id = 4 INTO ARRAY newly_created
    Assert.True(XSharp.MemVar.TryGet("newly_created", OUT VAR created))
    Assert.Equal(4, (INT)((ARRAY)created)[1])
    CheckInvisibleArray()
    LOCAL scalar := 11 AS INT
    TRY
        SELECT id FROM stock INTO ARRAY scalar
        Assert.Fail("Expected a scalar target error")
    CATCH ex AS Error
        Assert.Contains("array", ex:Message)
    END TRY
    Assert.Equal(11, scalar)
    LOCAL mixed := {{6, 60}, 7} AS ARRAY
    Assert.ThrowsAny<Exception>({ =>
        INSERT INTO stock FROM ARRAY mixed
    })
    Assert.Equal(1, RuntimeState.Tally)
    Assert.Equal(8, (INT)RecCount())
    Assert.ThrowsAny<Exception>({ => __SqlInsertFromObjectCommon("stock", NULL_OBJECT) })
    Assert.ThrowsAny<Exception>({ => __SqlInsertFromArrayCommon("stock", NULL_ARRAY) })
    Assert.ThrowsAny<Exception>({ => __SqlInsertMemVarCommon("missing") })
    Assert.Equal(8, (INT)RecCount())
    SELECT * FROM stock INTO CURSOR frozen
    Assert.ThrowsAny<Exception>({ =>
        INSERT INTO frozen FROM ARRAY flat
    })
    Assert.ThrowsAny<Exception>({ =>
        INSERT INTO frozen FROM NAME item
    })
    Assert.ThrowsAny<Exception>({ =>
        INSERT INTO frozen FROM MEMVAR
    })
    Assert.Equal("FROZEN", Alias():ToUpperInvariant())
    Assert.Equal(8, RuntimeState.Tally)
    RETURN

FUNCTION InsertLocals(id AS INT, qty AS INT, label AS STRING) AS VOID
    INSERT INTO stock FROM MEMVAR
    RETURN

FUNCTION CheckInvisibleArray() AS VOID
    LOCAL hiddenRows := {42} AS ARRAY
    #pragma options("memvar", off)
    SELECT id FROM stock ORDER BY id INTO ARRAY hiddenRows
    Assert.True(XSharp.MemVar.TryGet("hiddenRows", OUT VAR result))
    Assert.Equal(7, (INT)ALen((ARRAY)result))
    #pragma options("memvar", default)
    Assert.Equal(42, (INT)hiddenRows[1])
    RETURN

END NAMESPACE
