USING System
USING System.IO
USING Xunit
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Core.Tests
    PUBLIC CLASS CatalogTests
        [Theory, InlineData(".fpt"), InlineData(".cdx")];
        PUBLIC METHOD RejectOrphanAndInvalidHeader(extension AS STRING) AS VOID
            VAR folder := Directory.CreateDirectory(Path.Combine(Path.GetTempPath(), Guid.NewGuid():ToString("N")))
            TRY
                VAR target := Path.Combine(folder:FullName, "data.dbf")
                VAR companion := Path.ChangeExtension(target, extension)
                DbTableFileSwap.CheckCompanions(target)
                File.WriteAllText(companion, "unrelated")
                Assert.Throws<IOException>({ => DbTableFileSwap.CheckCompanions(target) })
                File.WriteAllBytes(target, BYTE[]{12})
                Assert.Throws<IOException>({ => DbTableFileSwap.CheckCompanions(target) })
                File.WriteAllBytes(target, BYTE[]{65})
                Assert.Throws<IOException>({ => DbTableFileSwap.CheckCompanions(target) })
                Assert.Equal("unrelated", File.ReadAllText(companion))
            FINALLY
                folder:Delete(TRUE)
            END TRY
            RETURN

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
