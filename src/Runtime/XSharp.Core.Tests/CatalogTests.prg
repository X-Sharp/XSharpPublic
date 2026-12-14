USING System.IO
USING Xunit
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Core.Tests
    PUBLIC CLASS CatalogTests
        [Fact];
        PUBLIC METHOD CatalogOwnership() AS VOID
            VAR root := Path.GetTempPath()
            VAR owner := Path.Combine(root, "first", "sales.dbc")
            Assert.True(DbcManager.BelongsToDatabase(Path.Combine(root, "first", ".", "SALES.DBC"), owner))
            Assert.False(DbcManager.BelongsToDatabase(Path.Combine(root, "second", "sales.dbc"), owner))
            Assert.False(DbcManager.BelongsToDatabase("", owner))
            Assert.False(DbcManager.BelongsToDatabase(NULL, owner))
            RETURN
    END CLASS
END NAMESPACE
