USING System
USING Xunit
USING XSharp

#include "EmbeddedSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSql.DialectTests
PUBLIC CLASS SelectTests
    [Theory, InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX"), InlineData("DBFVFP")];
    PUBLIC METHOD CursorResults(driver AS STRING) AS VOID
        VAR switchName := "XSharp.VFP.EmbeddedSql.DisableOptimizations"
        AppContext.TryGetSwitch(switchName, OUT VAR disabled)
        VAR previous := RuntimeState.Dialect
        VAR original := RddSetDefault()
        VAR fileName := System.IO.Path.Combine(System.IO.Path.GetTempPath(), Guid.NewGuid():ToString("N") + ".dbf")
        TRY
            VAR parts := SELF:GetType():Assembly:GetName():Name:Split(c'.')
            RuntimeState.Dialect := (XSharpDialect)Enum.Parse(TYPEOF(XSharpDialect), parts[parts:Length], TRUE)
            Assert.True(DbCreate(fileName, {{"id", "N", 8, 0}}, driver, TRUE, "items"))
            FOR VAR n := 1 TO 3
                DbAppend()
                FieldPut(1, n)
            NEXT
            VAR host := RuntimeState.Dialect
            VAR autoLock := RuntimeState.AutoLock
            VAR autoUnlock := RuntimeState.AutoUnLock
            FOR VAR pass := 1 TO 2
                AppContext.SetSwitch(switchName, pass == 2)
                CheckResults(1)
                Assert.Equal(host, RuntimeState.Dialect)
                Assert.Same(autoLock, RuntimeState.AutoLock)
                Assert.Same(autoUnlock, RuntimeState.AutoUnLock)
            NEXT
            Assert.Equal(original, RddSetDefault())
        FINALLY
            AppContext.SetSwitch(switchName, disabled)
            DbCloseAll()
            RuntimeState.Dialect := previous
            System.IO.File.Delete(fileName)
        END TRY
        RETURN
END CLASS

FUNCTION CheckResults(minimum AS INT) AS VOID
    LOCAL target := "hits" AS STRING
    #xtranslate id > minimum => id > 77
    SELECT id FROM items WHERE id > minimum ORDER BY id DESC INTO CURSOR (target)
    Assert.True(Used(target))
    Assert.Equal(2, RuntimeState.Tally)
    Assert.Equal(3, (INT)FieldGet(1))
    SELECT items
    Assert.Equal("ITEMS", Alias():ToUpperInvariant())
    SELECT a.id, b.id AS matched FROM items a LEFT JOIN hits b ON a.id = b.id ORDER BY a.id INTO CURSOR joined
    Assert.Equal(3, RuntimeState.Tally)
    Assert.True(RuntimeState.Workareas:CurrentWorkarea:GetValue(2) == DBNull.Value)
    SELECT id FROM items WHERE id IN (SELECT id FROM hits) INTO CURSOR subset READWRITE
    Assert.Equal(2, RuntimeState.Tally)
    SELECT a.id FROM joined a JOIN joined b ON a.matched = b.matched INTO CURSOR pairs
    Assert.Equal(2, RuntimeState.Tally)
    SELECT id FROM joined WHERE matched IS NULL AND .NULL. IS NULL INTO CURSOR unmatched
    Assert.Equal(1, RuntimeState.Tally)
    Assert.Equal(1, (INT)FieldGet(1))
    SELECT COUNT(matched) AS n FROM joined
    Assert.Equal(2, (INT)FieldGet(1))
    SELECT id, COUNT(*) AS n FROM items GROUP BY id ORDER BY id INTO CURSOR grouped
    Assert.Equal(3, RuntimeState.Tally)
    Assert.Equal(1, (INT)FieldGet(2))
    Assert.ThrowsAny<Exception>({ => __SqlSelectCursor("SELECT id FROM missing_source INTO CURSOR grouped") })
    Assert.Equal("GROUPED", Alias():ToUpperInvariant())
    Assert.Equal(3, RuntimeState.Tally)
    SELECT id FROM items WHERE id > 50 INTO CURSOR emptyset
    Assert.Equal(0, RuntimeState.Tally)
    Assert.ThrowsAny<Exception>({ => __SqlSelectCursor("SELECT id FROM items INTO ARRAY values") })
    Assert.ThrowsAny<Exception>({ => __SqlSelectCursor("SELECT * FROM missing_source") })
    Assert.ThrowsAny<Exception>({ => __SqlSelectCursor("SELECT id FROM items INTO TABLE persistent") })
    Assert.Equal("EMPTYSET", Alias():ToUpperInvariant())
    Assert.Equal(0, RuntimeState.Tally)
    RETURN
END NAMESPACE
