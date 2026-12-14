USING XSharp.TestSupport
USING System
USING XSharp.RDD
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests
    [Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS CatalogLinkTests
        [Fact];
        PUBLIC METHOD AddAndDetach() AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiCatalog()
                VAR database := DbcManager.ActiveDatabase
                CREATE TABLE linkrows FREE (id I, qty I NULL, note M)
                INSERT INTO linkrows VALUES (7, NULL, "original")
                INDEX ON id TAG id
                VAR fileName := (STRING)DbInfo(DBI_FULLPATH)
                USE IN linkrows
                VAR original := Convert.ToBase64String(System.IO.File.ReadAllBytes(fileName))
                CREATE CURSOR keeper (id I)
                VAR saved := Select()
                XunitAssert.True(__VFPAddTable(fileName, ""))
                XunitAssert.Equal(saved, Select())
                XunitAssert.Equal(3, database:FindTable("linkrows"):Fields:Count)
                XunitAssert.False(__VFPAddTable(fileName, "duplicate"))
                XunitAssert.Null(database:FindTable("duplicate"))
                RuntimeState.LastRddError := NULL
                BEGIN USING VAR held := System.IO.FileStream{fileName, System.IO.FileMode.Open, System.IO.FileAccess.Read, System.IO.FileShare.None}
                    XunitAssert.False(__VFPRemoveTable("linkrows", FALSE, FALSE))
                    XunitAssert.NotNull(database:FindTable("linkrows"))
                END USING
                RuntimeState.LastRddError := NULL
                XunitAssert.True(__VFPRemoveTable("linkrows", FALSE, FALSE))
                XunitAssert.Equal(saved, Select())
                XunitAssert.Null(database:FindTable("linkrows"))
                XunitAssert.Equal(original, Convert.ToBase64String(System.IO.File.ReadAllBytes(fileName)))
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", fileName, "verifyrows", FALSE, FALSE))
                XunitAssert.Equal(7, (INT)FieldGet(1))
                XunitAssert.True(IsNull(FieldGet(2)))
                XunitAssert.Equal("original", (STRING)FieldGet(3))
                XunitAssert.True(DbSeek(7))
            }, FALSE)
            RETURN
    END CLASS
END NAMESPACE
