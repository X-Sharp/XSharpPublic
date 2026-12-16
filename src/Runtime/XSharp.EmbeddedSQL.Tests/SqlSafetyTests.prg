USING XSharp.TestSupport
USING XSharp.RDD
USING System
USING System.Collections.Generic
USING System.IO
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests

PUBLIC CLASS SqlSafetyTests
    [Theory, InlineData(TRUE), InlineData(FALSE)];
    PUBLIC METHOD PathCollision(disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            VAR folder := Path.Combine(SetDefault(), "second")
            System.IO.Directory.CreateDirectory(folder)
            Check.True(System.IO.Directory.Exists(folder))
            PRIVATE otherPath := Path.Combine(folder, "orders.dbf")
            CREATE TABLE orders FREE (id I)
            INSERT INTO orders VALUES (11)
            VAR original := RuntimeState.Workareas:CurrentWorkarea
            Check.ThrowsAny<Exception>({ =>
                DROP TABLE (otherPath)
            })
            Check.True(Used("orders"))
            SELECT id FROM orders INTO TABLE (otherPath)
            Check.True(File.Exists(otherPath))
            Check.True(Used("orders"))
            Check.NotSame(original, RuntimeState.Workareas:CurrentWorkarea)
            DbCloseArea()
            INSERT INTO (otherPath) VALUES (22)
            VAR count := RuntimeState.Workareas:OpenAliases:Count
            INSERT INTO (otherPath) VALUES (33)
            Check.Equal(count, RuntimeState.Workareas:OpenAliases:Count)
            SELECT orders
            Check.Equal(1, (INT)RecCount())
            Check.Same(original, RuntimeState.Workareas:CurrentWorkarea)
            DROP TABLE (otherPath)
            Check.False(File.Exists(otherPath))
            SELECT orders
            Check.Same(original, RuntimeState.Workareas:CurrentWorkarea)
            Check.Equal(11, (INT)FieldGet(1))
        }, disabled)
        RETURN

    [Theory, InlineData(TRUE), InlineData(FALSE)];
    PUBLIC METHOD CursorFailure(disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR safetyfeed (id I)
            INSERT INTO safetyfeed VALUES (1)
            INSERT INTO safetyfeed VALUES (2)
            CREATE CURSOR previousout (id I)
            INSERT INTO previousout VALUES (7)
            VAR original := RuntimeState.Workareas:CurrentWorkarea
            Check.ThrowsAny<Exception>({ =>
                SELECT absentcolumn FROM safetyfeed INTO CURSOR previousout
            })
            Check.Same(original, RuntimeState.Workareas:CurrentWorkarea)
            Check.Equal(7, (INT)FieldGet(1))
            Check.ThrowsAny<Exception>({ =>
                SELECT id FROM safetyfeed UNION ALL SELECT id FROM safetyfeed ORDER BY 2 INTO CURSOR previousout
            })
            Check.False(Used("previousout"))
            Check.True(Used("safetyfeed"))
            Check.Equal(1, RuntimeState.Workareas:OpenAliases:Count)
        }, disabled)
        RETURN

    PRIVATE STATIC METHOD WithExclusiveSetting(exclusive AS LOGIC, work AS Action) AS VOID
        VAR previous := SetExclusive(exclusive)
        TRY
            RunInEmbeddedSqlScope(work, FALSE)
        FINALLY
            SetExclusive(previous)
        END TRY
        RETURN

    PRIVATE STATIC METHOD CheckExclusiveCursor(rdd AS IRdd, fileName AS STRING) AS VOID
        Check.True(rdd:Exclusive)
        Check.False((LOGIC)rdd:Info(DBI_SHARED, NULL))
        IF Environment.OSVersion:Platform == PlatformID.Win32NT
            VAR denied := Check.Throws<IOException>({ =>
                File.Open(fileName, FileMode.Open, FileAccess.Read, FileShare.ReadWrite):Dispose()
            })
            Check.Equal(32, _AND(denied:HResult, 65535))
        ENDIF
        RETURN

    [Theory, InlineData(TRUE), InlineData(FALSE)];
    PUBLIC METHOD TemporaryFlagAtCreation(exclusive AS LOGIC) AS VOID
        WithExclusiveSetting(exclusive, { =>
            VAR created := List<LOGIC>{}
            LOCAL observe := { sender, args =>
                IF args:Type == XSharp.RDD.Enums.DbNotificationType.FileCreate
                    Check.True(File.Exists((STRING)args:Data))
                    Check.IsAssignableFrom<FileStream>(sender:Info(DBI_FILESTREAM, NULL))
                    VAR temporary := (LOGIC)sender:Info(DBI_ISTEMPORARY, NULL)
                    Check.Equal(temporary, ((Workarea)sender):OpenInfo:CreateTemporary)
                    IF temporary
                        CheckExclusiveCursor(sender, (STRING)args:Data)
                    ENDIF
                    created:Add(temporary)
                ENDIF
            } AS XSharp.DbNotifyEventHandler
            CoreDb.Notify += observe
            TRY
                CREATE TABLE flag_src FREE (id I)
                INSERT INTO flag_src VALUES (7)
                SELECT id FROM flag_src INTO CURSOR flag_rw READWRITE
                SELECT id FROM flag_src INTO CURSOR flag_ro
                Check.Equal<LOGIC>(<LOGIC>{FALSE, TRUE, TRUE}, created)
                CloseCursorAndCheckStream(FALSE)

                SELECT id FROM flag_rw INTO CURSOR flag_rw READWRITE
                REPLACE id WITH 8
                Check.Equal(8, (INT)FieldGet(1))
                CloseCursorAndCheckStream(TRUE)

                created:Clear()
                SELECT id FROM flag_src UNION ALL SELECT id FROM flag_src INTO CURSOR flag_union
                Check.NotEmpty(created)
                Check.False(created:Contains(FALSE))
                Check.Equal(2, (INT)RecCount())
                CloseCursorAndCheckStream(FALSE)

                // INTO TABLE creates a temporary result and then stages the persistent table.
                created:Clear()
                SELECT id FROM flag_src INTO TABLE flag_copy
                Check.Equal<LOGIC>(<LOGIC>{TRUE, FALSE}, created)
                Check.False((LOGIC)DbInfo(DBI_ISTEMPORARY))
                Check.True((LOGIC)DbInfo(DBI_SHARED))
                Check.False((LOGIC)DbInfo(DBI_READONLY))
                Check.Equal(7, (INT)FieldGet(1))
            FINALLY
                CoreDb.Notify -= observe
            END TRY
        })
        RETURN

    PRIVATE STATIC METHOD CloseCursorAndCheckStream(writable AS LOGIC, keepFile := FALSE AS LOGIC) AS VOID
        VAR handle := (IntPtr)DbInfo(DBI_FILEHANDLE)
        VAR stream := FGetStream(handle)
        Check.NotNull(stream)
        Check.Same(stream, (OBJECT)DbInfo(DBI_FILESTREAM))
        Check.Equal(writable, stream:CanWrite)
        Check.Equal(!writable, (LOGIC)DbInfo(DBI_READONLY))
        Check.True((LOGIC)DbInfo(DBI_ISTEMPORARY))
        Check.True(IsExclusive(Alias()))
        VAR fileName := (STRING)DbInfo(DBI_FULLPATH)
        Check.True(File.Exists(fileName))
        CheckExclusiveCursor(RuntimeState.Workareas:CurrentWorkarea, fileName)
        IF keepFile
            DbInfo(DBI_ISTEMPORARY, FALSE)
        ENDIF
        DbCloseArea()
        Check.Null(FGetStream(handle))
        Check.False(stream:CanRead)
        Check.Equal(keepFile, File.Exists(fileName))
        RETURN

    [Theory, InlineData(TRUE), InlineData(FALSE)];
    PUBLIC METHOD CursorFileStreams(exclusive AS LOGIC) AS VOID
        WithExclusiveSetting(exclusive, { =>
            CREATE CURSOR streamsrc (id I)
            INSERT INTO streamsrc VALUES (7)
            VAR sourcePath := (STRING)DbInfo(DBI_FULLPATH)
            TRY
                CloseCursorAndCheckStream(TRUE, TRUE)
                Check.True(DbUseArea(TRUE, "DBFVFP", sourcePath, "streamsrc", FALSE, FALSE))
                DbInfo(DBI_ISTEMPORARY, TRUE)
            FINALLY
                IF !Used("streamsrc")
                    File.Delete(sourcePath)
                ENDIF
            END TRY

            SELECT id FROM streamsrc
            Check.Equal("QUERY", Alias())
            CloseCursorAndCheckStream(FALSE)
            SELECT id FROM streamsrc INTO CURSOR streamout READWRITE
            Check.Equal(7, (INT)FieldGet(1))
            INDEX ON id TAG byid
            VAR indexPath := Path.ChangeExtension((STRING)DbInfo(DBI_FULLPATH), ".cdx")
            Check.True(File.Exists(indexPath))
            CloseCursorAndCheckStream(TRUE)
            Check.False(File.Exists(indexPath))
            SELECT id FROM streamsrc INTO CURSOR streamsrc
            Check.False(File.Exists(sourcePath))
            Check.Equal(7, (INT)FieldGet(1))
            CloseCursorAndCheckStream(FALSE)
        })
        RETURN

    [Fact];
    PUBLIC METHOD MissingView() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR kept (id I)
            Check.ThrowsAny<Exception>({ => __SqlDropView("kept") })
            Check.True(Used("kept"))
        }, FALSE)
        RETURN

    [Theory, InlineData(TRUE), InlineData(FALSE)];
    PUBLIC METHOD UpdateValidation(disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR guarded (id I, qty I NOT NULL, opt I NULL)
            INSERT INTO guarded VALUES (1, 2, 3)
            VAR mismatch := Check.ThrowsAny<Error>({ =>
                UPDATE guarded SET id=5, qty="42"
            })
            Check.Equal(9u, mismatch:SubCode)
            Check.Equal(1, (INT)FieldGet(1))
            VAR violation := Check.ThrowsAny<Error>({ =>
                UPDATE guarded SET qty=.NULL.
            })
            Check.Equal(1581u, violation:SubCode)
            Check.Equal(2, (INT)FieldGet(2))
            UPDATE guarded SET id=6, qty=id, opt=.NULL.
            Check.Equal(6, (INT)FieldGet(2))
            Check.True(IsNull(FieldGet(3)))
            UPDATE guarded SET qty="bad" WHERE id=0
            Check.Equal(0, (INT)_TALLY)
        }, disabled)
        RETURN

    [Fact];
    PUBLIC METHOD CommonCommandsRespectCatalogOwnership() AS VOID
        RunInEmbeddedSqlScope({ =>
            CreateRiCatalog()
            VAR database := DbcManager.ActiveDatabase
            CREATE TABLE attached (id I)
            VAR original := RuntimeState.Workareas:CurrentWorkarea
            Check.ThrowsAny<Exception>({ => __SqlDropTableCommon("attached") })
            Check.ThrowsAny<Exception>({ => __SqlAlterTableCommon("ALTER TABLE attached ADD COLUMN bad I") })
            Check.Same(original, RuntimeState.Workareas:CurrentWorkarea)
            Check.NotNull(database:FindTable("attached"))
            Check.True(__SqlCreateTableCommon("CREATE TABLE separate (id I)"))
            Check.Null(database:FindTable("separate"))
            Check.True(__SqlDropTableCommon("separate"))
            Check.Same(database, DbcManager.ActiveDatabase)
            CREATE TABLE next_table (id I)
            Check.NotNull(database:FindTable("next_table"))
        }, FALSE)
        RETURN

    [Fact];
    PUBLIC METHOD CatalogIdentity() AS VOID
        RunInEmbeddedSqlScope({ =>
            CreateRiCatalog()
            VAR original := DbcManager.ActiveDatabase
            PRIVATE absentDb := Path.Combine(SetDefault(), "missing", "cascade_catalog.dbc")
            CREATE CURSOR feed (id I)
            INSERT INTO feed VALUES (1)
            Check.ThrowsAny<Exception>({ =>
                SELECT id FROM feed INTO TABLE unwanted DATABASE (absentDb)
            })
            Check.Same(original, DbcManager.ActiveDatabase)
            Check.Null(original:FindTable("unwanted"))
            Check.False(File.Exists(Path.Combine(SetDefault(), "unwanted.dbf")))
            CREATE TABLE persistent (id I)
            CREATE VIEW savedview AS SELECT id FROM persistent
            CREATE CURSOR savedview (k I)
            VAR unrelated := RuntimeState.Workareas:CurrentWorkarea
            DROP VIEW savedview
            Check.Same(unrelated, RuntimeState.Workareas:CurrentWorkarea)
            Check.Null(original:FindView("savedview"))
            PRIVATE linkedPath := Path.Combine(SetDefault(), "persistent.dbf")
            DbcManager.Activate(NULL)
            Check.ThrowsAny<Exception>({ =>
                DROP TABLE (linkedPath)
            })
            Check.ThrowsAny<Exception>({ =>
                SELECT id FROM feed INTO TABLE (linkedPath)
            })
            Check.True(File.Exists(linkedPath))
            Check.NotNull(original:FindTable("persistent"))
            Check.Null(DbcManager.ActiveDatabase)
        }, FALSE)
        RETURN

    [Theory, InlineData("DBFVFP"), InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX")];
    PUBLIC METHOD CallerLocks(driver AS STRING) AS VOID
        RunInEmbeddedSqlScope({ =>
            Check.True(DbCreate("owned.dbf", {{"id","N",8,0}}, driver, TRUE, "owned"))
            INSERT INTO owned VALUES (1)
            DbCloseArea()
            Check.True(DbUseArea(TRUE, driver, "owned.dbf", "owned", TRUE, FALSE))
            Check.True(DbRLock())
            INSERT INTO owned VALUES (2)
            Check.Equal(1, (INT)ALen(DbRLockList()))
            GO 1
            Check.True((LOGIC)DbRecordInfo(DBRI_LOCKED))
            Check.Equal(9u, Check.ThrowsAny<Error>({ =>
                UPDATE owned SET id="bad"
            }):SubCode)
            Check.Equal(1, (INT)FieldGet(1))
        }, FALSE)
        RETURN

    [Theory, InlineData(TRUE), InlineData(FALSE)];
    PUBLIC METHOD CallbackTarget(disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR guarded (id I)
            INSERT INTO guarded VALUES (1)
            INSERT INTO guarded VALUES (2)
            CREATE CURSOR unrelated (id I)
            INSERT INTO unrelated VALUES (88)
            UPDATE guarded SET id=SqlSwitchWriteArea(id) WHERE id=1
            Check.Equal(88, (INT)FieldGet(1))
            SELECT guarded
            GO 1
            Check.Equal(11, (INT)FieldGet(1))
            Check.ThrowsAny<Exception>({ =>
                UPDATE guarded SET id=SqlMoveWriteRow(id) WHERE id=11
            })
            GO 2
            Check.Equal(2, (INT)FieldGet(1))
        }, disabled)
        RETURN
END CLASS

END NAMESPACE

FUNCTION SqlSwitchWriteArea(id AS INT) AS INT
    DbSelectArea("unrelated")
    RETURN id + 10

FUNCTION SqlMoveWriteRow(id AS INT) AS INT
    DbGoTo(2)
    RETURN id + 10
