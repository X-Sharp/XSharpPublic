USING XSharp.TestSupport
USING System
USING XSharp.RDD
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests
    [Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS CatalogLinkTests
        [Theory, InlineData(FALSE, FALSE), InlineData(TRUE, FALSE)];
        [InlineData(FALSE, TRUE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD RemoveTableFiles(memo AS LOGIC, indexed AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiCatalog()
                IF memo
                    CREATE TABLE ownedrows (id I, body M)
                    INSERT INTO ownedrows VALUES (7, "memo")
                ELSE
                    CREATE TABLE ownedrows (id I)
                    INSERT INTO ownedrows VALUES (7)
                ENDIF
                IF indexed
                    INDEX ON id TAG id
                ENDIF
                VAR fileName := (STRING)DbInfo(DBI_FULLPATH)
                VAR memoPath := System.IO.Path.ChangeExtension(fileName, ".fpt")
                VAR indexPath := System.IO.Path.ChangeExtension(fileName, ".cdx")
                XunitAssert.Equal(memo, System.IO.File.Exists(memoPath))
                XunitAssert.Equal(indexed, System.IO.File.Exists(indexPath))
                USE IN ownedrows
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", fileName, "openone", TRUE, FALSE))
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", fileName, "opentwo", TRUE, TRUE))
                CREATE CURSOR keeper (id I)
                IF indexed
                    REMOVE TABLE ownedrows RECYCLE
                ELSE
                    REMOVE TABLE ownedrows DELETE
                ENDIF
                XunitAssert.True(Used("keeper"))
                XunitAssert.False(Used("openone"))
                XunitAssert.False(Used("opentwo"))
                XunitAssert.Null(DbcManager.ActiveDatabase:FindTable("ownedrows"))
                XunitAssert.False(System.IO.File.Exists(fileName))
                XunitAssert.False(System.IO.File.Exists(memoPath))
                XunitAssert.False(System.IO.File.Exists(indexPath))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD MissingRemovalTarget() AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiCatalog()
                CREATE TABLE lostrows (id I)
                VAR fileName := (STRING)DbInfo(DBI_FULLPATH)
                USE IN lostrows
                System.IO.File.Move(fileName, fileName + ".held")
                VAR stray := System.IO.Path.ChangeExtension(fileName, ".fpt")
                System.IO.File.WriteAllText(stray, "unrelated")
                XunitAssert.False(__VFPRemoveTable("lostrows", TRUE, FALSE))
                XunitAssert.Equal("unrelated", System.IO.File.ReadAllText(stray))
                XunitAssert.NotNull(DbcManager.ActiveDatabase:FindTable("lostrows"))
                RuntimeState.LastRddError := NULL
                System.IO.File.Move(stray, stray + ".held")
                XunitAssert.True(__VFPRemoveTable("lostrows", TRUE, FALSE))
                XunitAssert.Null(DbcManager.ActiveDatabase:FindTable("lostrows"))
            }, FALSE)
            RETURN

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
