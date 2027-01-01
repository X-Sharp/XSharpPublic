USING System
USING Xunit
USING XSharp

BEGIN NAMESPACE XSharp.EmbeddedSql.DialectTests

FUNCTION CreateWriteTable(path AS STRING, driver AS STRING) AS VOID
    Assert.True(DbCreate(path, {{"id", "N", 8, 0}, {"qty", "N", 8, 0}, {"label", "C", 12, 0}}, driver, TRUE, "stock"))
    RETURN

FUNCTION CheckWrites(path AS STRING, driver AS STRING, minimum AS INT) AS VOID
    CreateWriteTable(path, driver)
    LOCAL dest := "stock" AS STRING
    LOCAL increment := 3 AS INT
    Assert.True(Used(dest))
    RuntimeState.Tally := 37
    INSERT INTO stock VALUES (1, 10, "first")
    INSERT INTO (dest) (label, qty, id) VALUES (Left("second!", 6), 20, minimum)
    INSERT INTO &dest. (id, qty) VALUES (3, minimum * 15)
    Assert.Equal(37, RuntimeState.Tally)
    Assert.Equal(3, (INT)RecCount())
    Assert.Equal("", AllTrim((STRING)FieldGet(3)))

    INSERT INTO (dest) SELECT * FROM stock WHERE id = 0
    Assert.Equal(0, RuntimeState.Tally)
    Assert.Equal(3, (INT)RecCount())
    SELECT id, qty, label FROM stock WHERE id >= 2 INTO CURSOR feed
    Assert.Equal(2, RuntimeState.Tally)
    #xtranslate id >= localMinimum => id >= minimum
    UPDATE (dest) SET qty = qty + increment WHERE id >= localMinimum
    Assert.Equal(2, RuntimeState.Tally)
    Assert.Equal("FEED", Alias():ToUpperInvariant())
    INSERT INTO (dest) (id, qty, label) SELECT id + 2, qty, Upper(label) FROM feed WHERE id >= localMinimum
    Assert.Equal(2, RuntimeState.Tally)
    Assert.Equal("FEED", Alias():ToUpperInvariant())
    SELECT stock
    Assert.Equal(5, (INT)RecCount())
    DbGoTo(2)
    Assert.Equal(20 + increment, (INT)FieldGet(2))
    DbGoTo(4)
    Assert.Equal("SECOND", AllTrim((STRING)FieldGet(3)))

    UPDATE s SET qty = f.qty + 1 FROM stock s INNER JOIN feed f ON s.id = f.id
    Assert.Equal(2, RuntimeState.Tally)
    UPDATE stock SET qty = 50 WHERE id IN (SELECT id FROM feed WHERE qty = 30)
    Assert.Equal(1, RuntimeState.Tally)
    DELETE s FROM stock s, feed f WHERE s.id = f.id AND f.qty = 30
    Assert.Equal(1, RuntimeState.Tally)
    DELETE FROM (dest) WHERE id >= localMinimum AND id = 5
    Assert.Equal(1, RuntimeState.Tally)
    UPDATE stock SET qty = 88 WHERE id = 9
    Assert.Equal(0, RuntimeState.Tally)
    INSERT INTO stock SELECT id + 5, qty, label FROM stock WHERE id = 1
    Assert.Equal(1, RuntimeState.Tally)
    Assert.Equal(6, (INT)RecCount())
    DbCloseArea()
    Assert.True(DbUseArea(TRUE, driver, path, "stock", TRUE, FALSE))
    DbGoTo(2)
    Assert.Equal(21, (INT)FieldGet(2))
    DbGoTo(3)
    Assert.True(Deleted())
    Assert.Equal(50, (INT)FieldGet(2))
    DbGoTo(5)
    Assert.True(Deleted())
    DbGoTo(6)
    Assert.Equal(6, (INT)FieldGet(1))
    Assert.Equal("first", AllTrim((STRING)FieldGet(3)))

    Assert.True((LOGIC)DbRLock())
    UPDATE stock SET qty = 99 WHERE id = 1
    INSERT INTO stock VALUES (7, 7, "more")
    DELETE FROM stock WHERE id = 4
    UPDATE stock SET qty = 66 WHERE id = 6
    Assert.ThrowsAny<Error>({ =>
        UPDATE stock SET qty = "invalid" WHERE id = 1
    })
    Assert.Equal(1, RuntimeState.Tally)
    Assert.Equal(1, (INT)ALen(DbRLockList()))
    Assert.Equal(6, (INT)DbRLockList()[1])
    Assert.True(DbUnlock())
    Assert.True(FLock())
    UPDATE stock SET qty = 22 WHERE id = 2
    DELETE FROM stock WHERE id = 2
    Assert.Equal(1, RuntimeState.Tally)
    Assert.True((LOGIC)RuntimeState.Workareas:CurrentWorkarea:Info(XSharp.RDD.Enums.DbInfo.DBI_ISFLOCK, NULL))
    INSERT INTO &dest. VALUES (8, 8, "eight")
    INSERT INTO stock (id, qty, qty) VALUES (9, "ignored", 9)
    Assert.Equal(9, (INT)FieldGet(2))
    Assert.True((LOGIC)RuntimeState.Workareas:CurrentWorkarea:Info(XSharp.RDD.Enums.DbInfo.DBI_ISFLOCK, NULL))
    Assert.True(DbUnlock())
    RETURN

STATIC FUNCTION VerifyStockFilter() AS VOID
    Assert.Equal("STOCK", Alias():ToUpperInvariant())
    Assert.Equal("id = 2", DbFilter())
    DbGoTop()
    Assert.Equal(2, (INT)FieldGet(1))
    DbSkip()
    Assert.True(Eof())
    RETURN

FUNCTION CheckWorkAreaFilters(path AS STRING, driver AS STRING) AS VOID
    CreateWriteTable(path, driver)
    INSERT INTO stock VALUES (1, 10, "one")
    INSERT INTO stock VALUES (2, 20, "two")
    Assert.True(DbSetFilter({|| (INT)FieldGet(1) == 2}, "id = 2"))
    VerifyStockFilter()

    SELECT id FROM stock WHERE id = 1 INTO CURSOR hiddenrow
    Assert.Equal(1, RuntimeState.Tally)
    Assert.Equal(1, (INT)FieldGet(1))
    SELECT stock
    VerifyStockFilter()
    SELECT a.id FROM stock a JOIN stock b ON a.id = b.id INTO CURSOR pairs
    Assert.Equal(2, RuntimeState.Tally)
    SELECT stock
    VerifyStockFilter()

    UPDATE stock SET qty = 11 WHERE id = 1
    Assert.Equal(1, RuntimeState.Tally)
    VerifyStockFilter()
    Assert.ThrowsAny<Error>({ =>
        UPDATE stock SET qty = "invalid" WHERE id = 1
    })
    Assert.Equal(1, RuntimeState.Tally)
    VerifyStockFilter()

    INSERT INTO stock SELECT id + 2, qty, label FROM stock WHERE id = 1
    Assert.Equal(1, RuntimeState.Tally)
    Assert.Equal(3, (INT)FieldGet(1))
    Assert.Equal(11, (INT)FieldGet(2))
    VerifyStockFilter()
    DELETE FROM stock WHERE id = 1
    Assert.Equal(1, RuntimeState.Tally)
    VerifyStockFilter()
    DbGoTo(1)
    Assert.True(Deleted())
    SELECT id FROM stock WHERE id = 1 INTO CURSOR hiddenrow
    Assert.Equal(1, RuntimeState.Tally)
    SetDeleted(TRUE)
    SELECT id FROM stock WHERE id = 1 INTO CURSOR hiddenrow
    Assert.Equal(0, RuntimeState.Tally)
    SetDeleted(FALSE)
    RETURN

FUNCTION CheckWriteFailures(path AS STRING, driver AS STRING) AS VOID
    CreateWriteTable(path, driver)
    INSERT INTO stock VALUES (1, 42, "original")
    SELECT * FROM stock INTO CURSOR frozen
    VAR areas := RuntimeState.DataSession:OpenAliases:Count
    RuntimeState.Tally := 35
    Assert.ThrowsAny<Exception>({ =>
        INSERT INTO stock (id, qty) VALUES (8)
    })
    Assert.ThrowsAny<Exception>({ =>
        INSERT INTO stock (qty) VALUES ("invalid")
    })
    Assert.ThrowsAny<Exception>({ =>
        INSERT INTO stock (absent) VALUES (2)
    })
    Assert.ThrowsAny<Exception>({ =>
        INSERT INTO stock SELECT * FROM missingalias
    })
    Assert.ThrowsAny<Exception>({ =>
        UPDATE stock SET absent = 1
    })
    Assert.ThrowsAny<Exception>({ =>
        DELETE FROM stock WHERE id IN (SELECT id FROM missingalias)
    })
    Assert.ThrowsAny<Exception>({ =>
        UPDATE frozen SET qty = 1
    })
    Assert.ThrowsAny<Exception>({ =>
        DELETE FROM frozen
    })
    Assert.ThrowsAny<Exception>({ =>
        INSERT INTO frozen VALUES (1, 11, "invalid")
    })
    Assert.ThrowsAny<Exception>({ =>
        INSERT INTO stock SELECT * FROM frozen INTO CURSOR unwanted
    })
    Assert.False(Used("unwanted"))
    Assert.Equal(35, RuntimeState.Tally)
    Assert.Equal("FROZEN", Alias():ToUpperInvariant())
    Assert.Equal(areas, RuntimeState.DataSession:OpenAliases:Count)
    Assert.ThrowsAny<Exception>({ =>
        INSERT INTO stock (id) SELECT id, qty FROM frozen
    })
    Assert.Equal(1, RuntimeState.Tally)
    Assert.Equal(areas, RuntimeState.DataSession:OpenAliases:Count)
    SELECT * FROM frozen INTO CURSOR writable READWRITE
    UPDATE writable SET qty = 25
    Assert.Equal(1, RuntimeState.Tally)
    DbGoTop()
    Assert.Equal(25, (INT)FieldGet(2))
    SELECT stock
    Assert.Equal(1, (INT)RecCount())
    DbGoTop()
    Assert.False(Deleted())
    Assert.Equal(42, (INT)FieldGet(2))
    DbCloseArea()
    Assert.ThrowsAny<Exception>({ =>
        DELETE FROM (path)
    })
    Assert.ThrowsAny<Exception>({ =>
        UPDATE stock SET qty = 4
    })
    Assert.ThrowsAny<Exception>({ =>
        INSERT INTO stock VALUES (8, 8, "eight")
    })
    Assert.False(Used("stock"))
    RETURN

FUNCTION CheckLockedWrite(path AS STRING, driver AS STRING) AS VOID
    CreateWriteTable(path, driver)
    INSERT INTO stock VALUES (1, 10, "one")
    INSERT INTO stock VALUES (2, 20, "two")
    INSERT INTO stock VALUES (3, 30, "three")
    DbCloseArea()
    Assert.True(DbUseArea(TRUE, driver, path, "stock", TRUE, FALSE))
    DbGoTo(3)
    Assert.True((LOGIC)DbRLock())
    Assert.True(DbUseArea(TRUE, driver, path, "peer", TRUE, FALSE))
    DbGoTo(2)
    Assert.True((LOGIC)DbRLock())
    VAR tries := RuntimeState.LockTries
    TRY
        RuntimeState.LockTries := 1
        RuntimeState.Tally := 71
        VAR failure := Assert.ThrowsAny<Error>({ =>
            UPDATE stock SET qty = qty + 1
        })
        Assert.Equal(130u, failure:SubCode)
        Assert.Equal("PEER", Alias():ToUpperInvariant())
        Assert.Equal(71, RuntimeState.Tally)
        failure := Assert.ThrowsAny<Error>({ =>
            DELETE FROM stock
        })
        Assert.Equal(130u, failure:SubCode)
        Assert.Equal(71, RuntimeState.Tally)
        Assert.Equal(1, (INT)ALen(DbRLockList()))
        SELECT stock
        Assert.Equal(1, (INT)ALen(DbRLockList()))
        Assert.Equal(3, (INT)DbRLockList()[1])
        DbGoTo(1)
        Assert.True(Deleted())
        Assert.Equal(11, (INT)FieldGet(2))
        DbGoTo(2)
        Assert.False(Deleted())
        Assert.Equal(20, (INT)FieldGet(2))
    FINALLY
        RuntimeState.LockTries := tries
    END TRY
    RETURN

FUNCTION CheckIndexedWrite(path AS STRING, driver AS STRING) AS VOID
    CreateWriteTable(path, driver)
    VAR indexPath := path + IIF(driver == "DBFNTX", ".ntx", ".cdx")
    INSERT INTO stock VALUES (1, 10, "one")
    Assert.True(DbCreateIndex(indexPath, "id", {|| FieldGet(1)}, FALSE))
    INSERT INTO stock VALUES (2, 20, "two")
    UPDATE stock SET id = 3 WHERE id = 1
    Assert.Equal(1, RuntimeState.Tally)
    DELETE FROM stock WHERE id = 2
    Assert.Equal(1, RuntimeState.Tally)
    DbCloseArea()
    Assert.True(DbUseArea(TRUE, driver, path, "stock", FALSE, FALSE))
    Assert.True(DbSetIndex(indexPath))
    Assert.False(DbSeek(1))
    Assert.True(DbSeek(3))
    Assert.Equal(10, (INT)FieldGet(2))
    Assert.True(DbSeek(2))
    Assert.True(Deleted())
    RETURN

FUNCTION CheckNullWrites(path AS STRING) AS VOID
    Assert.True(DbCreate(path, {{"seq", "I:+", 4, 0}, {"qty", "I:0", 4, 0}, {"note", "C", 12, 0}}, "DBFVFP", TRUE, "numbers"))
    INSERT INTO numbers (qty, note) VALUES (19.8, "one")
    VAR first := (INT)FieldGet(1)
    Assert.Equal(19, (INT)FieldGet(2))
    INSERT INTO numbers (note, qty) VALUES ("two", NIL)
    Assert.Equal(first + 1, (INT)FieldGet(1))
    Assert.True(RuntimeState.Workareas:CurrentWorkarea:GetValue(2) == DBNull.Value)
    INSERT INTO numbers (qty, note) SELECT qty, note FROM numbers WHERE qty IS NULL
    Assert.Equal(1, RuntimeState.Tally)
    Assert.Equal(first + 2, (INT)FieldGet(1))
    Assert.True(RuntimeState.Workareas:CurrentWorkarea:GetValue(2) == DBNull.Value)
    UPDATE numbers SET qty = .NULL. WHERE qty = 19
    Assert.Equal(1, RuntimeState.Tally)
    UPDATE numbers SET qty = 12 WHERE qty IS NULL
    Assert.Equal(3, RuntimeState.Tally)
    DELETE FROM numbers WHERE qty IS NULL
    Assert.Equal(0, RuntimeState.Tally)
    Assert.ThrowsAny<Error>({ =>
        INSERT INTO numbers (note) VALUES (NIL)
    })
    Assert.Equal(3, (INT)RecCount())
    RETURN

END NAMESPACE
