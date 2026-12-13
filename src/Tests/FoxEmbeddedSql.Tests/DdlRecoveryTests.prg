USING System
USING System.IO
USING System.Reflection
USING XSharp.RDD
USING XSharp.RDD.Enums
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE FoxEmbeddedSql.Tests

    PUBLIC CLASS DdlRecoveryTests
        PRIVATE STATIC METHOD Install(callback AS Action<STRING, STRING>) AS VOID
            VAR flags := BindingFlags.NonPublic | BindingFlags.Static
            VAR swap := Type.GetType("XSharp.VFP.SqlTableFileSwap, XSharp.VFP", TRUE)
            swap:GetField("Fault", flags):SetValue(NULL, callback)
            TYPEOF(DbcManager):GetField("CatalogFault", flags):SetValue(NULL, callback)
            RETURN

        PRIVATE STATIC METHOD PrepareRows(linked AS LOGIC) AS VOID
            IF linked
                VAR database := Path.Combine(SetDefault(), "ddltest.dbc")
                XunitAssert.True(Dbc.Create(database))
                XunitAssert.True(Dbc.Open(database, FALSE, FALSE, FALSE))
                Dbc.Select("ddltest")
                CREATE TABLE ddlrows (id I PRIMARY KEY, note M, qty I NULL)
            ELSE
                CREATE TABLE ddlrows FREE (id I, note M, qty I NULL)
                INDEX ON id TAG id CANDIDATE
            ENDIF
            INSERT INTO ddlrows VALUES (1, "original", NULL)
            INSERT INTO ddlrows VALUES (2, "second", 22)
            DELETE FROM ddlrows WHERE id = 2
            OrdSetFocus("id")
            DbGoTo(2)
            RETURN

        PRIVATE STATIC METHOD ExecuteChange(command AS STRING) AS VOID
            SWITCH command
            CASE "create"
                CREATE TABLE ddlrows FREE (other I UNIQUE, body M)
            CASE "alter"
                ALTER TABLE ddlrows ADD COLUMN extra I
            CASE "drop"
                DROP TABLE ddlrows
            CASE "select"
                VAR safety := SetSafety()
                TRY
                    SetSafety(FALSE)
                    SELECT id FROM srcrows INTO TABLE ddlrows
                FINALLY
                    SetSafety(safety)
                END TRY
            END SWITCH
            RETURN

        [Theory];
        [InlineData("create", "create.stage", "", "")];
        [InlineData("create", "create.open", "", "area.restore")];
        [InlineData("create", "create.tag", "", "restore")];
        [InlineData("alter", "alter.partial", "", "")];
        [InlineData("alter", "alter.flush", "", "")];
        [InlineData("alter", "alter.copy", "", "stage.cleanup")];
        [InlineData("alter", "alter.index", "", "")];
        [InlineData("alter", "backup", ".dbf", "")];
        [InlineData("alter", "backup", ".fpt", "")];
        [InlineData("alter", "backup", ".cdx", "restore")];
        [InlineData("alter", "install", ".dbf", "")];
        [InlineData("alter", "install", ".fpt", "undo.install")];
        [InlineData("alter", "install", ".cdx", "restore")];
        [InlineData("alter", "alter.open", "", "area.restore")];
        [InlineData("drop", "backup", ".cdx", "restore")];
        [InlineData("drop", "catalog.changed", "", "catalog.restore")];
        [InlineData("drop", "catalog.changed", "", "catalog.flush")];
        [InlineData("alter", "catalog.changed", "", "catalog.restore")];
        [InlineData("select", "install", ".dbf", "restore")];
        PUBLIC METHOD RestoreOriginal(command AS STRING, stepName AS STRING, suffix AS STRING, secondary AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR linked := stepName:StartsWith("catalog.")
                IF command == "select"
                    CREATE CURSOR srcrows (id I)
                    INSERT INTO srcrows VALUES (9)
                ENDIF
                PrepareRows(linked)
                LOCAL fired := FALSE AS LOGIC
                LOCAL retried := FALSE AS LOGIC
                TRY
                    Install({ op, fileName =>
                        IF !fired .AND. op == stepName .AND. fileName:EndsWith(suffix, StringComparison.OrdinalIgnoreCase)
                            fired := TRUE
                            THROW IOException{"Injected " + op}
                        ENDIF
                        IF fired .AND. !retried .AND. op == secondary
                            retried := TRUE
                            THROW IOException{"Secondary " + op}
                        ENDIF
                    })
                    VAR failure := XunitAssert.ThrowsAny<Exception>({ => ExecuteChange(command) })
                    XunitAssert.Contains("Injected " + stepName, failure:ToString())
                    XunitAssert.False(failure IS AggregateException, failure:ToString())
                FINALLY
                    Install(NULL)
                END TRY
                XunitAssert.True(fired)
                XunitAssert.Equal(secondary:Length > 0, retried)
                XunitAssert.Equal("DDLROWS", Alias():ToUpperInvariant())
                XunitAssert.Equal(2, (INT)RecNo())
                XunitAssert.Equal("ID", ((STRING)OrdName()):ToUpperInvariant())
                XunitAssert.True(Deleted())
                DbCloseArea()
                IF linked
                    CLOSE DATABASES ALL
                    XunitAssert.True(Dbc.Open(Path.Combine(SetDefault(), "ddltest.dbc"), FALSE, FALSE, FALSE))
                    Dbc.Select("ddltest")
                    XunitAssert.Equal(3, DbcManager.ActiveDatabase:FindTable("ddlrows"):Fields:Count)
                ENDIF
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), "ddlrows.dbf"), "ddlrows", FALSE, FALSE))
                XunitAssert.Equal(3, (INT)FCount())
                XunitAssert.Equal(2, (INT)RecCount())
                XunitAssert.True(Seek(1, "ddlrows", "id"))
                XunitAssert.Equal("original", (STRING)FieldGet(2))
                XunitAssert.True(IsNull(FieldGet(3)))
                XunitAssert.Empty(Directory.GetFiles(SetDefault(), "_SQL*"))
                ExecuteChange(command)
            }, FALSE)
            RETURN

        [Theory, InlineData("catalog.link"), InlineData("catalog.changed"), InlineData("create.tag")];
        PUBLIC METHOD FailedRegistration(stepName AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(TRUE)
                TRY
                    Install({ op, fileName =>
                        IF op == stepName
                            THROW IOException{"Failed registration"}
                        ENDIF
                    })
                    VAR failure := XunitAssert.ThrowsAny<Exception>({ =>
                        CREATE TABLE newchild (id I PRIMARY KEY, parentid I REFERENCES ddlrows, description M)
                    })
                    XunitAssert.Contains("Failed registration", failure:ToString())
                FINALLY
                    Install(NULL)
                END TRY
                XunitAssert.False(Used("newchild"))
                XunitAssert.Null(DbcManager.ActiveDatabase:FindTable("newchild"))
                XunitAssert.Empty(Directory.GetFiles(SetDefault(), "newchild.*"))
                XunitAssert.Empty(Directory.GetFiles(SetDefault(), "_SQL*"))
                CREATE TABLE newchild (id I PRIMARY KEY, parentid I REFERENCES ddlrows, description M)
                DROP TABLE newchild
                DROP TABLE ddlrows
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD BackupCleanup(transient AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(FALSE)
                LOCAL attempts := 0 AS INT
                TRY
                    Install({ op, fileName =>
                        IF op == "cleanup" .AND. fileName:EndsWith(".dbf", StringComparison.OrdinalIgnoreCase)
                            attempts += 1
                            IF !transient .OR. attempts == 1
                                THROW IOException{"Blocked backup"}
                            ENDIF
                        ENDIF
                    })
                    ALTER TABLE ddlrows ADD COLUMN extra I
                FINALLY
                    Install(NULL)
                END TRY
                XunitAssert.Equal(2, attempts)
                XunitAssert.Equal(4, (INT)FCount())
                XunitAssert.Equal(IIF(transient, 0, 1), Directory.GetFiles(SetDefault(), "_SQLBAK*"):Length)
                XunitAssert.True(Seek(1, "ddlrows", "id"))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD RestoreDropAliases() AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(FALSE)
                DbCloseArea()
                VAR pathName := Path.Combine(SetDefault(), "ddlrows.dbf")
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", pathName, "firstalias", TRUE, FALSE))
                DbGoTo(2)
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", pathName, "secondalias", TRUE, TRUE))
                DbGoTo(1)
                TRY
                    Install({ op, fileName =>
                        IF op == "backup" .AND. fileName:EndsWith(".cdx", StringComparison.OrdinalIgnoreCase)
                            THROW IOException{"Blocked DROP"}
                        ENDIF
                    })
                    XunitAssert.ThrowsAny<IOException>({ => ExecuteChange("drop") })
                FINALLY
                    Install(NULL)
                END TRY
                XunitAssert.Equal("SECONDALIAS", Alias():ToUpperInvariant())
                XunitAssert.Equal(1, (INT)RecNo())
                XunitAssert.True((LOGIC)DbInfo(DBI_READONLY))
                DbSelectArea("firstalias")
                XunitAssert.Equal(2, (INT)RecNo())
                XunitAssert.False((LOGIC)DbInfo(DBI_READONLY))
                DROP TABLE ddlrows
                XunitAssert.False(Used("firstalias"))
                XunitAssert.False(Used("secondalias"))
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD AutoIncrementAfterFailedAlter(opened AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE autodd FREE (id I AUTOINC NEXTVALUE 10 STEP 3, note M)
                INSERT INTO autodd (note) VALUES ("original")
                IF !opened
                    DbCloseArea()
                ENDIF
                TRY
                    Install({ op, fileName =>
                        IF op == "alter.open"
                            THROW IOException{"Failed reopen"}
                        ENDIF
                    })
                    XunitAssert.ThrowsAny<IOException>({ =>
                        ALTER TABLE autodd ADD COLUMN extra I
                    })
                FINALLY
                    Install(NULL)
                END TRY
                XunitAssert.Equal(opened, Used("autodd"))
                IF !opened
                    XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), "autodd.dbf"), "autodd", FALSE, FALSE))
                ENDIF
                XunitAssert.Equal(2, (INT)FCount())
                INSERT INTO autodd (note) VALUES ("next")
                DbGoTo(2)
                XunitAssert.Equal(13, (INT)FieldGet(1))
                ALTER TABLE autodd ADD COLUMN extra I
                DbGoTo(1)
                XunitAssert.Equal(10, (INT)FieldGet(1))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD RestoreFieldProperties() AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(TRUE)
                CREATE TABLE ddrules (id I, qty I DEFAULT 5 CHECK qty >= 0)
                LOCAL attempts := 0 AS INT
                TRY
                    Install({ op, fileName =>
                        IF op == "catalog.changed"
                            THROW IOException{"After property update"}
                        ENDIF
                        IF op == "catalog.property.restore"
                            attempts += 1
                            IF attempts == 1
                                THROW IOException{"Transient restoration error"}
                            ENDIF
                        ENDIF
                    })
                    XunitAssert.ThrowsAny<IOException>({ =>
                        ALTER TABLE ddrules ALTER COLUMN qty I DEFAULT 7
                    })
                FINALLY
                    Install(NULL)
                END TRY
                XunitAssert.Equal(2, attempts)
                CLOSE DATABASES ALL
                XunitAssert.True(Dbc.Open(Path.Combine(SetDefault(), "ddltest.dbc"), FALSE, FALSE, FALSE))
                Dbc.Select("ddltest")
                INSERT INTO ddrules (id) VALUES (1)
                DbSelectArea("ddrules")
                DbGoTo(1)
                XunitAssert.Equal(5, (INT)FieldGet(2))
                XunitAssert.ThrowsAny<Error>({ =>
                    INSERT INTO ddrules VALUES (2, -1)
                })
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD PersistentRestoreFailureRetainsBackups() AS VOID
            RunInEmbeddedSqlScope({ =>
                PrepareRows(FALSE)
                LOCAL attempts := 0 AS INT
                TRY
                    Install({ op, fileName =>
                        IF op == "alter.open"
                            THROW IOException{"Initial failure"}
                        ENDIF
                        IF op == "restore" .AND. fileName:EndsWith(".fpt", StringComparison.OrdinalIgnoreCase)
                            attempts += 1
                            THROW IOException{"Blocked " + fileName}
                        ENDIF
                    })
                    VAR failure := XunitAssert.ThrowsAny<AggregateException>({ => ExecuteChange("alter") })
                    XunitAssert.Contains("Initial failure", failure:ToString())
                    XunitAssert.Contains("Blocked", failure:ToString())
                    XunitAssert.Contains("_SQLBAK", failure:ToString())
                FINALLY
                    Install(NULL)
                END TRY
                XunitAssert.Equal(2, attempts)
                XunitAssert.Equal(2, Directory.GetFiles(SetDefault(), "_SQLBAK*"):Length)
                XunitAssert.True(File.Exists(Path.Combine(SetDefault(), "ddlrows.cdx")))
                XunitAssert.False(Used("ddlrows"))
            }, FALSE)
            RETURN
    END CLASS
END NAMESPACE
