USING System
USING Xunit
USING XSharp

// Existing explicit includes must be harmless.
#include "EmbeddedSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSql.DialectTests
FUNCTION CheckCommands(path AS STRING) AS VOID
    Assert.True(DbCreate(path, {{"id", "N", 8, 0}, {"qty", "N", 8, 0}}, "DBFCDX", TRUE, "items"))
    INSERT INTO items VALUES (1, 0)
    LOCAL from := RuntimeState.CurrentWorkarea AS DWORD
    LOCAL areaName := "items" AS STRING
    SELECT id FROM items INTO CURSOR feed
    SELECT (from)
    Assert.Equal("ITEMS", Alias():ToUpperInvariant())
    SELECT 0
    SELECT &areaName
    Assert.Equal("ITEMS", Alias():ToUpperInvariant())
    SELECT feed
    SELECT Math.Max(from, from)
    Assert.Equal("ITEMS", Alias():ToUpperInvariant())
    UPDATE FROM feed ON FieldGet(1) REPLACE qty WITH IIF(Set(1), 1, 2)
    DbGoTop()
    Assert.True((INT)FieldGet(2) > 0)
    DELETE FOR from > 0
    DbGoTop()
    Assert.True(Deleted())
    VAR junk := path + ".tmp"
    System.IO.File.WriteAllText(junk, "test")
    DELETE FILE (junk)
    Assert.False(System.IO.File.Exists(junk))
    VAR bag := path + ".cdx"
    Assert.True(OrdCreate(bag, "from", "id", {|| FieldGet(1)}, FALSE))
    DELETE TAG from IN (bag)
    Assert.Equal(0, (INT)OrdCount())
    VAR structurePath := System.IO.Path.Combine(SetDefault(), "layout.dbf")
    CREATE (structurePath) ALIAS layout VIA "DBFCDX" NEW
    Assert.True(System.IO.File.Exists(structurePath))
    #xcommand SELECT id FROM custom => DbSelectArea("feed")
    SELECT id FROM custom
    Assert.Equal("FEED", Alias():ToUpperInvariant())
    RETURN
END NAMESPACE
