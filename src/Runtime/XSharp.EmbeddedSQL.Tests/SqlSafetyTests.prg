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
    [Theory, InlineData(".fpt", FALSE), InlineData(".cdx", FALSE), InlineData(".fpt", TRUE), InlineData(".cdx", TRUE)];
    PUBLIC METHOD CursorCompanionCollision(extension AS STRING, alterCursor AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR owner (id I)
            INSERT INTO owner VALUES (17)
            VAR original := RuntimeState.Workareas:CurrentWorkarea
            VAR path := System.IO.Path.ChangeExtension(DBF(), extension)
            File.WriteAllText(path, "unrelated")
            TRY
                Check.ThrowsAny<Exception>({ =>
                    IF alterCursor
                        ALTER TABLE owner ADD COLUMN extra I
                    ELSE
                        CREATE CURSOR owner (other I)
                    ENDIF
                })
                Check.Same(original, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(17, (INT)FieldGet(1))
                Check.Equal(1, (INT)FCount())
                DbCloseArea()
                Check.Equal("unrelated", File.ReadAllText(path))
            FINALLY
                File.Delete(path)
            END TRY
        }, FALSE)
        RETURN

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
        IF File.Exists(fileName) .AND. Environment.OSVersion:Platform == PlatformID.Win32NT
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
                    VAR temporary := (LOGIC)sender:Info(DBI_ISTEMPORARY, NULL)
                    Check.Equal(temporary, ((Workarea)sender):OpenInfo:CreateTemporary)
                    Check.Equal(!temporary, File.Exists((STRING)args:Data))
                    IF temporary
                        CheckExclusiveCursor(sender, (STRING)args:Data)
                    ELSE
                        Check.IsAssignableFrom<FileStream>(sender:Info(DBI_FILESTREAM, NULL))
                    ENDIF
                    created:Add(temporary)
                ENDIF
            } AS XSharp.DbNotifyEventHandler
            CoreDb.Notify += observe
            TRY
                CREATE TABLE flag_src FREE (id I)
                INSERT INTO flag_src VALUES (7)
                SELECT id FROM flag_src INTO CURSOR flag_rw READWRITE
                Check.Equal(DBF(), (STRING)DbInfo(DBI_FULLPATH))
                Check.False(File.Exists(DBF()))
                SELECT id FROM flag_src INTO CURSOR flag_ro
                Check.Equal<LOGIC>(<LOGIC>{FALSE, TRUE, TRUE}, created)
                Check.False(File.Exists(DBF()))
                CloseCursorAndCheckStream(FALSE)

                SELECT id FROM flag_rw INTO CURSOR flag_rw READWRITE
                REPLACE id WITH 8
                Check.Equal(8, (INT)FieldGet(1))
                Check.False(File.Exists(DBF()))
                CloseCursorAndCheckStream(TRUE)

                created:Clear()
                SELECT id FROM flag_src UNION ALL SELECT id FROM flag_src INTO CURSOR flag_union
                Check.NotEmpty(created)
                Check.False(created:Contains(FALSE))
                Check.Equal(2, (INT)RecCount())
                Check.False(File.Exists(DBF()))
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
        VAR fileName := (STRING)DbInfo(DBI_FULLPATH)
        VAR handle := (IntPtr)DbInfo(DBI_FILEHANDLE)
        Check.True(File.Exists(fileName))
        VAR stream := FGetStream(handle)
        Check.NotNull(stream)
        Check.Same(stream, (OBJECT)DbInfo(DBI_FILESTREAM))
        Check.True(stream:CanWrite)
        Check.Equal(!writable, (LOGIC)DbInfo(DBI_READONLY))
        Check.Equal(!writable, (LOGIC)DbInfo(DBI_ISREADONLY))
        Check.Equal(!writable, ((Workarea)RuntimeState.Workareas:CurrentWorkarea):OpenInfo:ReadOnly)
        Check.True((LOGIC)DbInfo(DBI_ISTEMPORARY))
        Check.True(IsExclusive(Alias()))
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
            Check.False(File.Exists(DBF()))
            CloseCursorAndCheckStream(FALSE)
            SELECT id FROM streamsrc INTO CURSOR streamout READWRITE
            Check.Equal(7, (INT)FieldGet(1))
            VAR resultPath := DBF()
            Check.False(File.Exists(resultPath))
            INDEX ON id TAG byid
            VAR indexPath := Path.ChangeExtension(resultPath, ".cdx")
            Check.False(File.Exists(indexPath))
            INSERT INTO streamout VALUES (8)
            Check.True(DbSeek(7))
            REPLACE id WITH 9
            DbCommit()
            Check.False(DbSeek(7))
            Check.True(DbSeek(9))
            Check.False(File.Exists(indexPath))
            Check.False(File.Exists(resultPath))
            DbCloseArea()
            Check.False(File.Exists(resultPath))
            Check.False(File.Exists(indexPath))
            SELECT id FROM streamsrc INTO CURSOR streamsrc
            Check.False(File.Exists(sourcePath))
            Check.False(File.Exists(DBF()))
            Check.Equal(7, (INT)FieldGet(1))
            CloseCursorAndCheckStream(FALSE)
        })
        RETURN

    [Theory, InlineData(TRUE, FALSE), InlineData(FALSE, FALSE), InlineData(FALSE, TRUE)];
    PUBLIC METHOD CopyMemoryCursor(raw AS LOGIC, indexed AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR file_src (id I)
            INSERT INTO file_src VALUES (7)
            SELECT id FROM file_src INTO CURSOR file_copy READWRITE
            VAR source := DBF()
            DbCommit()
            Check.False(File.Exists(source))
            VAR target := Path.Combine(SetDefault(), "copied.dbf")
            IF indexed
                INDEX ON id TAG byid
                COPY TO (target) WITH CDX
                Check.False(File.Exists(source))
                Check.False(File.Exists(Path.ChangeExtension(source, ".cdx")))
                Check.True(File.Exists(Path.ChangeExtension(target, ".cdx")))
            ELSEIF raw
                Check.True(DBFileCopy((IntPtr)DbInfo(DBI_FILEHANDLE), target, source))
                Check.True(File.Exists(source))
                Check.Equal(7, (INT)FieldGet(1))
            ELSE
                Check.True(DbCopy(target))
            ENDIF
            DbCloseArea()
            Check.False(File.Exists(source))
            Check.True(DbUseArea(TRUE, "DBFVFP", target, "copied", FALSE, TRUE))
            IF indexed
                Check.True(Seek(7, "copied", "byid"))
            ENDIF
            Check.Equal(7, (INT)FieldGet(1))
        }, FALSE)
        RETURN

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    PUBLIC METHOD AlterMemoryCursor(blockMemo AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR file_src (id I, notes M)
            INSERT INTO file_src VALUES (7, "saved")
            SELECT * FROM file_src INTO CURSOR file_alter READWRITE
            INDEX ON id TAG byid
            VAR source := DBF()
            VAR indexPath := Path.ChangeExtension(source, ".cdx")
            VAR memoPath := Path.ChangeExtension(source, ".fpt")
            Check.False(File.Exists(source))
            Check.False(File.Exists(indexPath))
            Check.False(File.Exists(memoPath))
            IF blockMemo
                File.WriteAllText(memoPath, "unrelated")
                TRY
                    Check.Throws<RddError>({ => __SqlAlterTableCommon("ALTER TABLE file_alter ADD COLUMN extra I") })
                    RuntimeState.LastRddError := NULL
                    Check.Equal("unrelated", File.ReadAllText(memoPath))
                    Check.True((LOGIC)DbInfo(DBI_ISTEMPORARY))
                    Check.Equal(2, (INT)FCount())
                    Check.True(Seek(7, "file_alter", "byid"))
                    Check.Equal("saved", (STRING)FieldGet(2))
                FINALLY
                    File.Delete(memoPath)
                END TRY
            ENDIF
            Check.True(__SqlAlterTableCommon("ALTER TABLE file_alter ADD COLUMN extra I"))
            Check.True(File.Exists(source))
            Check.True(File.Exists(memoPath))
            Check.True((LOGIC)DbInfo(DBI_ISTEMPORARY))
            Check.Equal(3, (INT)FCount())
            Check.True(Seek(7, "file_alter", "byid"))
            Check.Equal(7, (INT)FieldGet(1))
            Check.Equal("saved", (STRING)FieldGet(2))
            DbCloseArea()
            Check.False(File.Exists(source))
            Check.False(File.Exists(indexPath))
            Check.False(File.Exists(memoPath))
        }, FALSE)
        RETURN

    [Fact];
    PUBLIC METHOD TemporaryCursorPathCollision() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR collision_src (id I)
            INSERT INTO collision_src VALUES (7)
            INDEX ON id TAG byid
            VAR paths := List<STRING>{}
            LOCAL extension := ".dbf" AS STRING
            LOCAL occupy := { sender, args =>
                IF args:Type == XSharp.RDD.Enums.DbNotificationType.FileCreate .AND. (LOGIC)sender:Info(DBI_ISTEMPORARY, NULL)
                    VAR fileName := Path.ChangeExtension((STRING)args:Data, extension)
                    Check.False(File.Exists(fileName))
                    File.WriteAllText(fileName, "unrelated")
                    paths:Add(fileName)
                ENDIF
            } AS XSharp.DbNotifyEventHandler
            CoreDb.Notify += occupy
            TRY
                LOCAL rows := __FoxArray{1, 1} AS __FoxArray
                SELECT a.id FROM collision_src a JOIN collision_src b ON a.id=b.id INTO ARRAY rows
                Check.Equal(7, (INT)rows[1, 1])
                // Only the array result needs a temporary DBF. Force a snapshot for the second join.
                Check.Single(paths)
                OrdScope(0, 7)
                SELECT a.id FROM collision_src a JOIN collision_src b ON a.id=b.id INTO ARRAY rows
                OrdScope(0, NIL)
                Check.Equal(7, (INT)rows[1, 1])
                Check.Equal(3, paths:Count)
                SELECT id FROM collision_src INTO CURSOR collision_ro
                VAR result := RuntimeState.Workareas:CurrentWorkarea
                Check.Throws<RddError>({ => result:Info(DBI_FILEHANDLE, NULL) })
                RuntimeState.LastRddError := NULL
                Check.True((LOGIC)DbInfo(DBI_READONLY))
                Check.Equal(7, (INT)FieldGet(1))
                DbCloseArea()
                Check.False(Used("collision_ro"))
                Check.ThrowsAny<Exception>({ =>
                    SELECT id FROM collision_src UNION ALL SELECT id FROM collision_src ORDER BY 2 INTO CURSOR collision_union READWRITE
                })
                Check.False(Used("collision_union"))
                Check.Equal(1, RuntimeState.Workareas:OpenAliases:Count)
                extension := ".cdx"
                SELECT id FROM collision_src INTO CURSOR collision_src READWRITE
                Check.Equal(7, (INT)FieldGet(1))
                Check.Contains(Path.ChangeExtension(DBF(), extension), paths)
                Check.False(File.Exists(DBF()))
                DbCloseArea()
                FOREACH VAR fileName IN paths
                    Check.Equal("unrelated", File.ReadAllText(fileName))
                NEXT
            FINALLY
                CoreDb.Notify -= occupy
                FOREACH VAR fileName IN paths
                    File.Delete(fileName)
                NEXT
            END TRY
        }, FALSE)
        RETURN

    [Theory, InlineData("move", TRUE), InlineData("move", FALSE), InlineData("close", TRUE), ;
        InlineData("close", FALSE), InlineData("rename", FALSE), InlineData("dispose", FALSE)];
    PUBLIC METHOD ReplacedDuringCursorCreation(change AS STRING, fail AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR handoff_src (id I, notes M)
            INSERT INTO handoff_src VALUES (1, "saved")
            VAR areas := RuntimeState.Workareas
            VAR original := areas:CurrentWorkarea
            VAR replacement := Workarea{}
            LOCAL staged := NULL AS Workarea
            VAR failure := InvalidOperationException{"Injected SELECT cursor failure"}
            LOCAL onCreate := { sender, args =>
                IF args:Type == XSharp.RDD.Enums.DbNotificationType.FileCreate
                    staged := (Workarea)sender
                    Check.IsAssignableFrom<FileStream>(sender:Info(DBI_MEMOSTREAM, NULL))
                    replacement:SetOpenInfo(staged:OpenInfo:Clone(), ".dbf", TRUE)
                    IF change == "rename"
                        sender:Alias := original:Alias
                        RETURN
                    ELSEIF change == "dispose"
                        Check.True(sender:Close())
                        RETURN
                    ENDIF
                    // Reuse even the same path, so alias and filename cannot distinguish the two.
                    IF change == "move"
                        Check.True(areas:MoveArea(sender, areas:FindEmptyArea(TRUE), "movedcursor"))
                    ELSE
                        Check.True(areas:CloseArea(sender))
                    ENDIF
                    Check.True(areas:SetArea(replacement:OpenInfo:Workarea, replacement))
                    IF fail
                        THROW failure
                    ENDIF
                ENDIF
            } AS XSharp.DbNotifyEventHandler
            CoreDb.Notify += onCreate
            TRY
                VAR caught := Check.ThrowsAny<Exception>({ =>
                    SELECT * FROM handoff_src INTO CURSOR handoff_src
                })
                IF fail
                    Check.Same(failure, caught)
                ENDIF
                Check.NotNull(staged)
                Check.True(staged:Closed)
                Check.False(File.Exists(Path.ChangeExtension(replacement:FileName, ".fpt")))
                Check.Same(original, areas:CurrentWorkarea)
                Check.Same(original, areas:GetRDD(areas:FindAlias(original:Alias)))
                Check.Equal("saved", (STRING)FieldGet(2))
                IF change == "rename" .OR. change == "dispose"
                    Check.Equal(1, areas:OpenAliases:Count)
                ELSE
                    Check.Same(replacement, areas:GetRDD(areas:FindAlias(replacement:Alias)))
                    Check.False(replacement:Closed)
                    Check.Equal(2, areas:OpenAliases:Count)
                ENDIF
            FINALLY
                CoreDb.Notify -= onCreate
                areas:CloseArea(replacement)
            END TRY
        }, FALSE)
        RETURN

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    PUBLIC METHOD FailedCursorCreation(withMemo AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR handoff_src (id I, notes M)
            INSERT INTO handoff_src VALUES (1, "saved")
            VAR original := RuntimeState.Workareas:CurrentWorkarea
            LOCAL captured := "" AS STRING
            LOCAL fail := { sender, args =>
                IF args:Type == XSharp.RDD.Enums.DbNotificationType.FileCreate
                    captured := (STRING)args:Data
                    Check.False(File.Exists(Path.ChangeExtension(captured, ".fpt")))
                    IF withMemo
                        Check.IsAssignableFrom<FileStream>(sender:Info(DBI_MEMOSTREAM, NULL))
                    ELSE
                        File.WriteAllText(Path.ChangeExtension(captured, ".fpt"), "unrelated")
                    ENDIF
                    Check.False(File.Exists(captured))
                    THROW InvalidOperationException{"Injected SELECT cursor failure"}
                ENDIF
            } AS XSharp.DbNotifyEventHandler
            CoreDb.Notify += fail
            TRY
                Check.Throws<InvalidOperationException>({ =>
                    IF withMemo
                        SELECT * FROM handoff_src INTO CURSOR handoff_src
                    ELSE
                        SELECT id FROM handoff_src INTO CURSOR handoff_result
                    ENDIF
                })
                Check.NotEmpty(captured)
                Check.False(File.Exists(captured))
                Check.False(Used("handoff_result"))
                Check.Same(original, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal("saved", (STRING)FieldGet(2))
                Check.Equal(1, RuntimeState.Workareas:OpenAliases:Count)
                VAR companion := Path.ChangeExtension(captured, ".fpt")
                IF withMemo
                    Check.False(File.Exists(companion))
                ELSE
                    Check.Equal("unrelated", File.ReadAllText(companion))
                ENDIF
            FINALLY
                CoreDb.Notify -= fail
                IF !withMemo .AND. !String.IsNullOrEmpty(captured)
                    File.Delete(Path.ChangeExtension(captured, ".fpt"))
                ENDIF
            END TRY
        }, FALSE)
        RETURN

    [Theory, InlineData(FALSE, FALSE), InlineData(FALSE, TRUE), InlineData(TRUE, FALSE)];
    PUBLIC METHOD FailedUnionCopy(reuseBranch AS LOGIC, disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            VAR areas := RuntimeState.Workareas
            CREATE CURSOR unrelated (id I)
            INSERT INTO unrelated VALUES (42)
            VAR replacement := areas:CurrentWorkarea
            CREATE CURSOR copy_src (id I)
            INSERT INTO copy_src VALUES (1)
            VAR original := areas:CurrentWorkarea
            LOCAL branch := NULL AS IRdd
            LOCAL fault := NULL AS DbfWriteFault
            LOCAL onCreate := { sender, args =>
                IF args:Type == XSharp.RDD.Enums.DbNotificationType.FileCreate
                    IF !String.Equals(sender:Alias, "copy_result", StringComparison.OrdinalIgnoreCase)
                        branch := sender
                    ELSEIF reuseBranch
                        // Replace the last branch after schema merging, before its rows are read.
                        VAR area := branch:Area
                        VAR name := branch:Alias
                        Check.True(areas:CloseArea(area))
                        Check.True(areas:MoveArea(replacement, area, name))
                    ELSE
                        // Appending the second branch saves the first result record.
                        fault := DbfWriteFault{(DBF)sender}
                    ENDIF
                ENDIF
            } AS XSharp.DbNotifyEventHandler
            CoreDb.Notify += onCreate
            TRY
                _TALLY := 77
                VAR failure := Check.ThrowsAny<Error>({ =>
                    SELECT id FROM copy_src UNION ALL SELECT id FROM copy_src INTO CURSOR copy_result
                })
                IF reuseBranch
                    Check.Contains("temporary cursor changed", failure:Message)
                    Check.Same(replacement, areas:GetRDD(areas:FindAlias(replacement:Alias)))
                    Check.Equal(42, (INT)replacement:GetValue(1))
                ELSE
                    Check.Same(fault:Failure, failure:InnerException)
                ENDIF
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("copy_result"))
                Check.Same(original, areas:CurrentWorkarea)
                Check.Equal(2, areas:OpenAliases:Count)
            FINALLY
                CoreDb.Notify -= onCreate
                fault?:Dispose()
            END TRY
        }, disabled)
        RETURN

    [Theory, InlineData("DBF", FALSE), InlineData("DBFNTX", FALSE), InlineData("DBFCDX", FALSE), InlineData("DBFVFP", FALSE), ;
        InlineData("DBF", TRUE), InlineData("DBFNTX", TRUE), InlineData("DBFCDX", TRUE), InlineData("DBFVFP", TRUE)];
    PUBLIC METHOD FailedSourceSave(driver AS STRING, disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            Check.True(DbCreate("pending.dbf", {{"id","N",8,0}}, driver, TRUE, "pending"))
            INSERT INTO pending VALUES (1)
            INSERT INTO pending VALUES (2)
            IF driver != "DBF"
                Check.True(DbCreateIndex("pending", "id"))
            ENDIF
            GO 2
            VAR source := (DBF)RuntimeState.Workareas:CurrentWorkarea
            Check.True(source:PutValue(1, 3))
            _TALLY := 77
            VAR fault := DbfWriteFault{source}
            TRY
                VAR failure := Check.Throws<RddError>({ =>
                    SELECT id FROM pending WHERE id=3 INTO CURSOR saved_rows
                })
                Check.Equal((DWORD)Gencode.EG_WRITE, failure:GenCode)
                Check.Same(fault:Failure, failure:InnerException)
                Check.Equal(77, (INT)_TALLY)
                Check.False(Used("saved_rows"))
                Check.Same(source, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(2u, source:RecNo)
                Check.True(source:IsHot)
                Check.Equal(3, Convert.ToInt32(source:GetValue(1)))
            FINALLY
                fault:Dispose()
            END TRY
            IF driver == "DBFNTX" .OR. driver == "DBFCDX"
                // The failed SELECT must not leave the proposed key in the live order.
                source:Info(DBI_ROLLBACK, NULL)
                Check.False(DbSeek(3))
                Check.True(DbSeek(2))
                Check.Equal(2u, source:RecNo)
                Check.True(source:PutValue(1, 3))
            ENDIF
            SELECT id FROM pending WHERE id=3 INTO CURSOR saved_rows
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(3, (INT)FieldGet(1))
        }, disabled)
        RETURN

    [Fact];
    PUBLIC METHOD FailedTableStageSave() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE TABLE stage_dest FREE (id I)
            INSERT INTO stage_dest VALUES (42)
            VAR path := DBF()
            DbCloseArea()
            VAR original := Convert.ToBase64String(File.ReadAllBytes(path))
            CREATE CURSOR stage_src (id I)
            INSERT INTO stage_src VALUES (1)
            VAR source := RuntimeState.Workareas:CurrentWorkarea
            LOCAL fault := NULL AS DbfWriteFault
            LOCAL onCreate := { sender, args =>
                IF args:Type == XSharp.RDD.Enums.DbNotificationType.FileCreate .AND. !(LOGIC)sender:Info(DBI_ISTEMPORARY, NULL)
                    fault := DbfWriteFault{(DBF)sender}
                ENDIF
            } AS XSharp.DbNotifyEventHandler
            VAR safety := SetSafety()
            CoreDb.Notify += onCreate
            TRY
                SetSafety(FALSE)
                _TALLY := 77
                VAR failure := Check.ThrowsAny<Error>({ =>
                    SELECT id FROM stage_src INTO TABLE stage_dest
                })
                Check.True(fault != NULL, failure:Message)
                Check.Same(fault:Failure, failure:InnerException)
                Check.Equal(77, (INT)_TALLY)
                Check.Same(source, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(1, RuntimeState.Workareas:OpenAliases:Count)
                Check.Equal(original, Convert.ToBase64String(File.ReadAllBytes(path)))
                Check.Empty(Directory.GetFiles(SetDefault(), "*_SQLSEL*"))
            FINALLY
                SetSafety(safety)
                CoreDb.Notify -= onCreate
                IF fault != NULL
                    fault:Dispose()
                ENDIF
            END TRY
        }, FALSE)
        RETURN

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    PUBLIC METHOD FailedCursorFlush(replaceSource AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR flush_src (id I, notes M)
            INSERT INTO flush_src VALUES (1, "saved")
            VAR areas := RuntimeState.Workareas
            VAR original := areas:CurrentWorkarea
            LOCAL staged := NULL AS DBF
            LOCAL fault := NULL AS DbfWriteFault
            LOCAL onCreate := { sender, args =>
                IF args:Type == XSharp.RDD.Enums.DbNotificationType.FileCreate
                    staged := (DBF)sender
                    Check.IsAssignableFrom<FileStream>(sender:Info(DBI_FILESTREAM, NULL))
                    Check.IsAssignableFrom<FileStream>(sender:Info(DBI_MEMOSTREAM, NULL))
                    fault := DbfWriteFault{staged}
                ENDIF
            } AS XSharp.DbNotifyEventHandler
            CoreDb.Notify += onCreate
            TRY
                VAR failure := Check.Throws<RddError>({ =>
                    IF replaceSource
                        SELECT * FROM flush_src INTO CURSOR flush_src
                    ELSE
                        SELECT * FROM flush_src INTO CURSOR flush_result
                    ENDIF
                })
                Check.Equal((DWORD)Gencode.EG_WRITE, failure:GenCode)
                Check.Same(fault:Failure, failure:InnerException)
                Check.Equal(staged:FileName, failure:FileName)
                Check.True(staged:Closed)
                Check.False(File.Exists(staged:FileName))
                Check.False(File.Exists(Path.ChangeExtension(staged:FileName, ".fpt")))
                IF replaceSource
                    // VFP closes the original once replacement has started.
                    Check.True(((Workarea)original):Closed)
                    Check.Empty(areas:OpenAliases)
                ELSE
                    Check.Equal(1, areas:OpenAliases:Count)
                    Check.Same(original, areas:CurrentWorkarea)
                    Check.True(original:GoTop())
                    Check.Equal("saved", (STRING)FieldGet(2))
                ENDIF
            FINALLY
                CoreDb.Notify -= onCreate
                fault?:Dispose()
            END TRY
        }, FALSE)
        RETURN

    [Theory, InlineData(FALSE, FALSE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE), InlineData(TRUE, TRUE)];
    PUBLIC METHOD ReadOnlyCursorStreams(withMemo AS LOGIC, replaceSource AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR stream_src (id I, notes M)
            INSERT INTO stream_src VALUES (1, "saved")
            VAR originalArea := VoDbGetSelect()
            VAR resultAlias := IIF(replaceSource, "stream_src", "stream_result")
            LOCAL created := NULL AS IRdd
            LOCAL stream := NULL AS FileStream
            LOCAL stageArea := 0 AS DWORD
            LOCAL stageAlias := "" AS STRING
            LOCAL observe := { sender, args =>
                Check.NotEqual(XSharp.RDD.Enums.DbNotificationType.FileOpen, args:Type)
                IF args:Type == XSharp.RDD.Enums.DbNotificationType.FileCreate
                    Check.Null(created)
                    created := sender
                    stageArea := sender:Area
                    stageAlias := sender:Alias
                    Check.False(File.Exists((STRING)args:Data))
                    stream := IIF(replaceSource, FGetStream((IntPtr)sender:Info(DBI_FILEHANDLE, NULL)), ;
                        (FileStream)sender:Info(DBI_FILESTREAM, NULL))
                ENDIF
            } AS XSharp.DbNotifyEventHandler
            CoreDb.Notify += observe
            TRY
                __SqlSelect("SELECT " + IIF(withMemo, "*", "id") + " FROM stream_src INTO CURSOR " + resultAlias)
            FINALLY
                CoreDb.Notify -= observe
            END TRY
            Check.Same(created, RuntimeState.Workareas:CurrentWorkarea)
            IF replaceSource
                Check.Equal(originalArea, VoDbGetSelect())
                Check.Equal(originalArea, RuntimeState.Workareas:FindAlias(resultAlias))
                Check.Equal(originalArea, ((Workarea)created):OpenInfo:Workarea)
                Check.Equal(created:Alias, ((Workarea)created):OpenInfo:Alias)
                Check.Null(RuntimeState.Workareas:GetRDD(stageArea))
                Check.False(Used(stageAlias))
            ENDIF
            Check.Same(stream, (OBJECT)DbInfo(DBI_FILESTREAM))
            Check.Equal(1, (INT)FieldGet(1))
            VAR memoPath := Path.ChangeExtension(DBF(), ".fpt")
            Check.False(File.Exists(memoPath))
            IF withMemo
                VAR memo := (FileStream)DbInfo(DBI_MEMOSTREAM)
                Check.True(File.Exists(memoPath))
                Check.True(memo:CanWrite)
                Check.Same(memo, FGetStream((IntPtr)DbInfo(DBI_MEMOHANDLE)))
                Check.Throws<RddError>({ => created:PutValue(2, "changed") })
                RuntimeState.LastRddError := NULL
                Check.Equal("saved", (STRING)FieldGet(2))
            ENDIF
            CloseCursorAndCheckStream(FALSE)
            Check.False(File.Exists(memoPath))
        }, FALSE)
        RETURN

    [Theory, InlineData(0), InlineData(4094), InlineData(4095)];
    PUBLIC METHOD ReadOnlyCursorSize(rows AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR size_src (id I, label C(251))
            FOR VAR n := 1 TO rows
                DbAppend()
                FieldPut(1, n)
            NEXT
            SELECT id, label AS LongDisplayLabel FROM size_src INTO CURSOR size_result NOFILTER
            Check.Equal("ID", FieldName(1))
            Check.Equal("LONGDISPLAYLABEL", FieldName(2))
            Check.Equal(2, (INT)FieldPos("LongDisplayLabel"))
            Check.Equal(rows, (INT)RecCount())
            Check.Equal(rows == 0, Eof())
            Check.True((LOGIC)DbInfo(DBI_READONLY))
            DbCommit()
            Check.ThrowsAny<Error>({ =>
                INSERT INTO size_result VALUES (0, "denied")
            })
            IF rows > 0
                INDEX ON id TAG byid
                Check.True(DbSeek(rows))
                Check.True((LOGIC)DbInfo(DBI_READONLY))
                Check.False(File.Exists(Path.ChangeExtension(DBF(), ".cdx")))
                Check.ThrowsAny<Error>({ =>
                    UPDATE size_result SET id=0
                })
                Check.ThrowsAny<Error>({ =>
                    DELETE FROM size_result
                })
                DbGoTop()
                Check.False(Deleted())
                Check.Equal(1, (INT)FieldGet(1))
                DbGoBottom()
                Check.Equal(rows, (INT)FieldGet(1))
            ENDIF
            DbCommit()
            Check.Equal(rows, (INT)RecCount())
            // 4094 records of 256 bytes plus the header fit in 1 MiB.
            Check.Equal(rows == 4095, File.Exists(DBF()))
            VAR originalPath := DBF()
            SELECT * FROM size_result INTO CURSOR size_result NOFILTER
            Check.False(File.Exists(originalPath))
            Check.Equal(rows == 4095, File.Exists(DBF()))
            Check.Equal(rows, (INT)RecCount())
            Check.Equal(rows == 0, Eof())
            Check.Equal("LONGDISPLAYLABEL", FieldName(2))
            CloseCursorAndCheckStream(FALSE)
        }, FALSE)
        RETURN

    [Theory, InlineData(0), InlineData(32), InlineData(1048576)];
    PUBLIC METHOD MemoCursorSize(memoSize AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR size_src (id I, notes M NULL)
            VAR payload := Replicate("x", (DWORD)memoSize)
            IF memoSize > 0
                DbAppend()
                FieldPut(1, 1)
                FieldPut(2, payload)
                INSERT INTO size_src VALUES (2, .NULL.)
            ENDIF
            SELECT * FROM size_src INTO CURSOR size_result READWRITE
            VAR oldMemo := Path.ChangeExtension(DBF(), ".fpt")
            VAR spilled := memoSize == 1048576
            Check.False(File.Exists(DBF()))
            Check.Equal(spilled, File.Exists(oldMemo))
            IF memoSize > 0
                Check.Equal(payload, (STRING)FieldGet(2))
                payload += "!"
                FieldPut(2, payload)
                DbCommit()
            ENDIF
            SELECT * FROM size_result INTO CURSOR size_result
            Check.True((LOGIC)DbInfo(DBI_READONLY))
            Check.False(File.Exists(oldMemo))
            Check.Equal(IIF(memoSize == 0, 0, 2), (INT)RecCount())
            IF memoSize > 0
                Check.Equal(payload, (STRING)FieldGet(2))
                DbSkip()
                Check.True(IsNull(FieldGet(2)))
            ENDIF
            VAR memoPath := Path.ChangeExtension(DBF(), ".fpt")
            Check.False(File.Exists(DBF()))
            Check.Equal(spilled, File.Exists(memoPath))
            DbCloseArea()
            Check.False(File.Exists(memoPath))
        }, FALSE)
        RETURN

    PRIVATE STATIC METHOD CountCursorReaders(source AS IRdd, work AS Action) AS INT
        VAR readers := List<IRdd>{}
        LOCAL observe := { sender, args =>
            IF args:Type == XSharp.RDD.Enums.DbNotificationType.FileOpen
                Check.NotSame(source, sender)
                Check.NotEqual(source:Area, sender:Area)
                Check.True((LOGIC)sender:Info(DBI_ISREADONLY, NULL))
                Check.Equal(source:GetType(), sender:GetType())
                VAR temporary := (LOGIC)source:Info(DBI_ISTEMPORARY, NULL)
                Check.Equal(temporary, (LOGIC)sender:Info(DBI_ISTEMPORARY, NULL))
                VAR storage := source:Info(DBI_CURSORSTORAGE, NULL)
                Check.NotNull(storage)
                Check.Same(storage, sender:Info(DBI_CURSORSTORAGE, NULL))
                // Requesting a memo stream would force an in-memory FPT to disk.
                IF source IS DBFCDX .AND. !temporary
                    Check.Same(source:Info(DBI_MEMOSTREAM, NULL), sender:Info(DBI_MEMOSTREAM, NULL))
                ENDIF
                readers:Add(sender)
            ENDIF
        } AS XSharp.DbNotifyEventHandler
        CoreDb.Notify += observe
        TRY
            work()
        FINALLY
            CoreDb.Notify -= observe
        END TRY
        FOREACH VAR reader IN readers
            Check.True(((Workarea)reader):Closed)
        NEXT
        RETURN readers:Count

    [Theory, InlineData("DBF", FALSE), InlineData("DBFCDX", FALSE), InlineData("DBFVFP", FALSE), ;
        InlineData("DBFCDX", TRUE), InlineData("DBFVFP", TRUE)];
    PUBLIC METHOD ExclusiveTableReaders(driver AS STRING, independent AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            Check.True(DbCreate("chain.dbf", {{"id","N",8,0},{"amount","N",8,0}}, driver, TRUE, "chain"))
            FOR VAR n := 1 TO 4
                INSERT INTO chain VALUES (n, n * 10)
            NEXT
            IF independent
                INDEX ON amount TAG byamount OF amounts.cdx
                INDEX ON id TAG byid OF ids.cdx ADDITIVE
                Check.Equal(2, BagCount())
            ELSEIF driver != "DBF"
                INDEX ON id TAG byid
            ENDIF
            VAR source := RuntimeState.Workareas:CurrentWorkarea
            DbSetFilter("id < 4")
            DbGoTo(2)
            Check.Equal(1, CountCursorReaders(source, { =>
                SELECT a.id, b.amount FROM chain a JOIN chain b ON b.id = a.id + 1 ORDER BY a.id INTO CURSOR pairs
            }))
            VerifyTable(3, "Both aliases ignore SET FILTER", TRUE, {{1, 20}, {2, 30}, {3, 40}})
            Check.True(CountCursorReaders(source, { =>
                SELECT a.id FROM chain a WHERE EXISTS (SELECT b.id FROM chain b WHERE b.id > a.id) ;
                    ORDER BY a.id INTO CURSOR pairs
            }) > 0)
            VerifyTable(3, "Correlated query ignores SET FILTER", TRUE, {{1}, {2}, {3}})
            DbSelectArea("chain")
            Check.Equal(2, (INT)RecNo())
            Check.Equal("id < 4", DbFilter())
            DbSetFilter(NULL)
            Check.True(CoreDb.UseCursorAgain(TRUE, source, "oldchain"))
            UPDATE chain SET amount = p.amount FROM oldchain p WHERE chain.id = p.id + 1
            Check.Equal(3, (INT)_TALLY)
            DbSelectArea("chain")
            VerifyTable(4, "UPDATE FROM snapshots the reader", TRUE, {{1, 10}, {2, 10}, {3, 20}, {4, 30}})
        }, FALSE)
        RETURN

    [Theory, InlineData(FALSE, FALSE), InlineData(FALSE, TRUE), InlineData(TRUE, FALSE), InlineData(TRUE, TRUE)];
    PUBLIC METHOD TransactionTableReaders(linked AS LOGIC, publish AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            IF linked
                CREATE DATABASE reader_db
                CREATE TABLE chain (id I PRIMARY KEY, amount I, LongDescription M)
            ELSE
                CREATE TABLE chain FREE (id I, amount I, notes M)
                INDEX ON id TAG byid
                Check.True(MakeTransactable())
            ENDIF
            INSERT INTO chain VALUES (1, 10, "first")
            INSERT INTO chain VALUES (2, 20, "second")
            VAR amountPath := Path.Combine(SetDefault(), "amounts.cdx")
            INDEX ON amount TAG byamount OF (amountPath) ADDITIVE
            VAR writer := RuntimeState.Workareas:CurrentWorkarea
            VAR tablePath := DBF()
            BEGIN TRANSACTION
                UPDATE chain SET amount = 11 WHERE id = 1
                INSERT INTO chain VALUES (3, 30, "third")
                IF !linked
                    // The transaction still has changes for the detached CDX.
                    Check.True(OrdListClear())
                    Check.Null(writer:Info(DBI_CURSORSTORAGE, NULL))
                    Check.ThrowsAny<Error>({ =>
                        USE (tablePath) AGAIN IN 0 ALIAS oldchain NOUPDATE
                    })
                    Check.False(Used("oldchain"))
                    Check.Same(writer, RuntimeState.Workareas:CurrentWorkarea)
                    Check.Equal(0, CountCursorReaders(writer, { =>
                        SELECT a.id, b.amount FROM chain a JOIN chain b ON a.id = b.id ORDER BY a.id INTO CURSOR pairs
                    }))
                    VerifyTable(3, "Snapshot includes staged changes", TRUE, {{1, 11}, {2, 20}, {3, 30}})
                    DbSelectArea("chain")
                    Check.True(OrdListAdd(amountPath))
                ENDIF
                USE (tablePath) AGAIN IN 0 ALIAS oldchain NOUPDATE
                DbSelectArea("oldchain")
                VAR reader := RuntimeState.Workareas:CurrentWorkarea
                Check.True(IsTransactable())
                Check.True(IsReadOnly())
                Check.Same(writer:Info(DBI_CURSORSTORAGE, NULL), reader:Info(DBI_CURSORSTORAGE, NULL))
                SET ORDER TO TAG byamount
                Check.True(DbSeek(30))
                IF linked
                    Check.Equal(3, (INT)FieldPos("LongDescription"))
                    Check.Equal(writer:GetField(3):ColumnName, reader:GetField(3):ColumnName)
                ENDIF
                Check.Equal(1, CountCursorReaders(reader, { =>
                    SELECT b.* FROM oldchain a JOIN oldchain b ON a.id = b.id ORDER BY b.id INTO CURSOR pairs
                }))
                IF linked
                    Check.Equal(3, (INT)FieldPos("LongDescription"))
                ENDIF
                VerifyTable(3, "SQL reader sees staged rows", TRUE, {{1, 11, "first"}, {2, 20, "second"}, {3, 30, "third"}})
                UPDATE chain SET amount = p.amount FROM oldchain p WHERE chain.id = p.id + 1
                Check.Equal(2, (INT)_TALLY)
                DbSelectArea("oldchain")
                Check.False(DbSeek(30))
                Check.True(DbSeek(20))
                Check.Equal(3, (INT)FieldGet(1))
                VerifyTable(3, "UPDATE FROM snapshots staged amounts", FALSE, {{1, 11}, {2, 11}, {3, 20}})
            IF publish
                END TRANSACTION
                VerifyTable(3, "Reader sees committed rows", FALSE, {{1, 11}, {2, 11}, {3, 20}})
            ELSE
                ROLLBACK
                VerifyTable(2, "Reader sees restored rows", FALSE, {{1, 10}, {2, 20}})
            ENDIF
            Check.Equal(!publish, DbSeek(10))
            IF linked
                Check.ThrowsAny<Error>({ =>
                    ALTER TABLE chain ADD COLUMN extra I
                })
                Check.Equal(1708u, Check.ThrowsAny<Error>({ =>
                    DROP TABLE chain
                }):SubCode)
                Check.NotNull(DbcManager.ActiveDatabase:FindTable("chain"))
                Check.Same(writer, RuntimeState.Workareas:GetRDD(writer:Area))
                Check.Same(reader, RuntimeState.Workareas:GetRDD(reader:Area))
                SELECT LongDescription FROM oldchain WHERE id = 1 INTO CURSOR pairs
                VerifyTable(1, "Attached catalog field survives rejected DDL", TRUE, {{"first"}})
            ENDIF
        }, FALSE)
        RETURN

    [Theory, InlineData(TRUE), InlineData(FALSE)];
    PUBLIC METHOD DuplicateCursorReaders(disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR reader_src (id I, qty I NULL)
            INSERT INTO reader_src VALUES (1, 10)
            INSERT INTO reader_src VALUES (2, 20)
            INSERT INTO reader_src VALUES (3, .NULL.)
            SELECT id, qty AS LongQuantityName FROM reader_src INTO CURSOR reader_rows
            VAR source := RuntimeState.Workareas:CurrentWorkarea
            DbGoTo(2)
            Check.Equal(2, CountCursorReaders(source, { =>
                SELECT a.id, b.LongQuantityName AS MiddleQty, c.LongQuantityName AS LastQty ;
                    FROM reader_rows a JOIN reader_rows b ON b.id = a.id + 1 ;
                    JOIN reader_rows c ON c.id = b.id + 1 INTO CURSOR reader_result
            }))
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(1, (INT)FieldGet(1))
            Check.Equal(20, (INT)FieldGet(2))
            Check.True(IsNull(FieldGet(3)))
            Check.True(CountCursorReaders(source, { =>
                SELECT a.id FROM reader_rows a WHERE EXISTS ;
                    (SELECT b.id FROM reader_rows b WHERE b.id > a.id) INTO CURSOR reader_result
            }) > 0)
            Check.Equal(2, (INT)RecCount())
            Check.Equal(2, (INT)source:RecNo)
            Check.Same(source, RuntimeState.Workareas:GetRDD(source:Area))
            Check.False(File.Exists((STRING)source:Info(DBI_FULLPATH, NULL)))
            Check.Equal(3, RuntimeState.Workareas:OpenAliases:Count)
        }, disabled)
        RETURN

    [Theory, InlineData(TRUE), InlineData(FALSE)];
    PUBLIC METHOD DuplicateCursorFilters(disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR filter_src (id I)
            INSERT INTO filter_src VALUES (1)
            INSERT INTO filter_src VALUES (2)
            INSERT INTO filter_src VALUES (3)
            INSERT INTO filter_src VALUES (4)
            VAR source := RuntimeState.Workareas:CurrentWorkarea
            DbSetFilter("id < 4")
            Check.Equal(1, CountCursorReaders(source, { =>
                SELECT s.id AS sid, t.id AS tid FROM filter_src s INNER JOIN filter_src t ;
                    ON s.id = t.id ORDER BY s.id INTO CURSOR filtered_rows
            }))
            VerifyTable(4, "Both aliases ignore SET FILTER", FALSE, {{1, 1}, {2, 2}, {3, 3}, {4, 4}})
            DbSelectArea("filter_src")
            LOCAL joinRows := { =>
                SELECT a.id, b.id AS secondid FROM filter_src a CROSS JOIN filter_src b INTO CURSOR filtered_rows
            } AS Action
            // The description need not be equivalent to the supplied closure.
            VAR limit := 2
            LOCAL predicate := {|| (INT)FieldGet(1) <= limit } AS CODEBLOCK
            DbSetFilter(predicate, "id > 100")
            DbGoTop()
            Check.False(Eof())
            Check.Equal(1, CountCursorReaders(source, joinRows))
            Check.Equal(16, (INT)RecCount())
            DbSelectArea("filter_src")
            Check.Equal("id > 100", DbFilter())
            DbGoBottom()
            Check.Equal(limit, (INT)FieldGet(1))
            DbSetFilter("filter_src->id > 2")
            Check.Equal(1, CountCursorReaders(source, joinRows))
            Check.Equal(16, (INT)RecCount())
            DbSelectArea("filter_src")
            Check.Equal("filter_src->id > 2", DbFilter())
            DbGoTop()
            Check.Equal(3, (INT)FieldGet(1))
            DbSetFilter(NULL)
            INDEX ON id TAG byid
            OrdScope(0, 3)
            Check.Equal(0, CountCursorReaders(source, joinRows))
            VerifyTable(4, "Scoped order uses a snapshot", TRUE, {{3, 3}, {3, 4}, {4, 3}, {4, 4}})
            DbSelectArea("filter_src")
            Check.Equal(3, (INT)OrdScope(0))
            OrdScope(0, NIL)
            VAR selected := Path.Combine(SetDefault(), "selected.cdx")
            INDEX ON id TAG someids OF (selected) FOR id < 3 ADDITIVE
            Check.NotNull(source:Info(DBI_CURSORSTORAGE, NULL))
            Check.Equal(0, CountCursorReaders(source, joinRows))
            VerifyTable(4, "Conditional order uses a snapshot", TRUE, {{1, 1}, {1, 2}, {2, 1}, {2, 2}})
        }, disabled)
        RETURN

    [Theory, InlineData(TRUE, FALSE), InlineData(FALSE, FALSE), InlineData(TRUE, TRUE), InlineData(FALSE, TRUE)];
    PUBLIC METHOD DuplicateCursorOrders(disabled AS LOGIC, multiCdx AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR indexed_src (id I, grp I)
            INSERT INTO indexed_src VALUES (2, 7)
            INSERT INTO indexed_src VALUES (1, 7)
            INSERT INTO indexed_src VALUES (3, 5)
            INDEX ON grp TAG bygroup
            IF multiCdx
                // The same tag name in the first CDX orders the rows differently.
                VAR idBag := Path.Combine(SetDefault(), "ids.cdx")
                INDEX ON id TAG bygroup OF (idBag) ADDITIVE
            ELSE
                INDEX ON id TAG byid
            ENDIF
            OrdDescend(,, TRUE)
            DbGoTo(2)
            VAR source := RuntimeState.Workareas:CurrentWorkarea
            VAR before := SqlOptimizationCount("IndexJoins")
            Check.Equal(1, CountCursorReaders(source, { =>
                SELECT a.id, b.id AS secondid FROM indexed_src a INNER JOIN indexed_src b ;
                    ON a.grp = b.grp ORDER BY a.id, b.id INTO CURSOR indexed_result
            }))
            VerifySqlOptimization("IndexJoins", before)
            VerifyTable(5, "Self-join uses the matching tag", TRUE, {{1, 1}, {1, 2}, {2, 1}, {2, 2}, {3, 3}})
            DbSelectArea("indexed_src")
            Check.Equal(2, (INT)RecNo())
            Check.Equal(2, (INT)OrdNumber())
            Check.True(OrdDescend())
            DbSetFilter("id > 1")
            Check.Equal(1, CountCursorReaders(source, { =>
                SELECT a.id, b.id AS secondid FROM indexed_src a CROSS JOIN indexed_src b INTO CURSOR indexed_result
            }))
            VerifyTable(9, "Both aliases retain descending order and ignore SET FILTER", TRUE, ;
                {{3, 3}, {3, 2}, {3, 1}, {2, 3}, {2, 2}, {2, 1}, {1, 3}, {1, 2}, {1, 1}})
            Check.Equal(2, (INT)source:RecNo)
            Check.False(File.Exists(Path.ChangeExtension((STRING)source:Info(DBI_FULLPATH, NULL), ".cdx")))
        }, disabled)
        RETURN

    [Theory, InlineData(TRUE), InlineData(FALSE)];
    PUBLIC METHOD PendingCursorKeys(disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR indexed_src (id I)
            INSERT INTO indexed_src VALUES (1)
            INSERT INTO indexed_src VALUES (2)
            INDEX ON id TAG byid
            DbGoTo(1)
            VAR writer := (DBFVFP)RuntimeState.Workareas:CurrentWorkarea
            Check.True(CoreDb.UseCursorAgain(TRUE, writer, "indexed_reader"))
            Check.True(writer:PutValue(1, 7))
            VAR before := QueryOptimizerIndexSeekCount()
            SELECT id FROM indexed_reader WHERE id = 7 INTO CURSOR indexed_result
            VerifyIndexEqualitySeek(before, FALSE)
            VerifyTable(1, "Pending key is visible to a natural-order scan", TRUE, {{7}})
            Check.True(writer:IsHot)
            writer:Info(DBI_ROLLBACK, NULL)
            SELECT id FROM indexed_reader WHERE id = 7 INTO CURSOR indexed_result
            VerifyTable(0, "Rolled back key is absent", TRUE)
            Check.True(writer:PutValue(1, 7))
            Check.True(writer:GoCold())
            before := QueryOptimizerIndexSeekCount()
            SELECT id FROM indexed_reader WHERE id = 7 INTO CURSOR indexed_result
            VerifyIndexEqualitySeek(before, !disabled)
            VerifyTable(1, "Saved key is visible to an indexed lookup", TRUE, {{7}})
        }, disabled)
        RETURN

    [Theory, InlineData(TRUE), InlineData(FALSE)];
    PUBLIC METHOD DuplicateCursorMemos(disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR memo_src (id I, notes M NULL)
            INSERT INTO memo_src VALUES (1, "first")
            INSERT INTO memo_src VALUES (2, "second")
            INSERT INTO memo_src VALUES (3, .NULL.)
            INSERT INTO memo_src VALUES (4, "hidden")
            SELECT * FROM memo_src INTO CURSOR memo_src READWRITE
            INDEX ON id TAG byid
            VAR source := RuntimeState.Workareas:CurrentWorkarea
            VAR sourcePath := DBF()
            DbSetFilter("id < 4")
            DbGoTo(2)
            LOCAL joinRows := { =>
                SELECT a.notes AS prevnote, b.notes AS nextnote FROM memo_src a ;
                    JOIN memo_src b ON b.id = a.id + 1 ORDER BY a.id INTO CURSOR memo_result
            } AS Action
            Check.Equal(1, CountCursorReaders(source, joinRows))
            Check.False(File.Exists(Path.ChangeExtension(DBF(), ".fpt")))
            VerifyTable(3, "Independent memo positions", TRUE, {{"first", "second"}, {"second", NULL}, {NULL, "hidden"}})
            Check.True(CountCursorReaders(source, { =>
                SELECT a.id FROM memo_src a WHERE EXISTS ;
                    (SELECT b.id FROM memo_src b WHERE b.id > a.id) ORDER BY a.id INTO CURSOR memo_result
            }) > 0)
            VerifyTable(3, "Memo source without memo projection ignores SET FILTER", TRUE, {{1}, {2}, {3}})
            DbSelectArea("memo_src")
            Check.Equal(2, (INT)RecNo())
            Check.Equal("second", (STRING)FieldGet(2))
            Check.Equal("id < 4", DbFilter())
            DbSetFilter("memo_src->id = 4")
            OrdScope(1, 3)
            Check.Equal(0, CountCursorReaders(source, joinRows))
            Check.False(File.Exists(sourcePath))
            Check.False(File.Exists(Path.ChangeExtension(sourcePath, ".fpt")))
            Check.False(File.Exists(Path.ChangeExtension(sourcePath, ".cdx")))
            Check.NotSame(source:Info(DBI_MEMOSTREAM, NULL), (OBJECT)DbInfo(DBI_MEMOSTREAM))
            VerifyTable(2, "Scoped memo source uses a snapshot", TRUE, {{"first", "second"}, {"second", NULL}})
        }, disabled)
        RETURN

    [Theory, InlineData(TRUE, TRUE), InlineData(FALSE, TRUE), InlineData(TRUE, FALSE), InlineData(FALSE, FALSE)];
    PUBLIC METHOD UpdateCursorSnapshot(disabled AS LOGIC, explicitReader AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR chain (id I, parentid I, amount I)
            FOR VAR n := 1 TO 4
                INSERT INTO chain VALUES (n, n - 1, n * 10)
            NEXT
            INDEX ON amount TAG byamount
            VAR target := RuntimeState.Workareas:CurrentWorkarea
            IF explicitReader
                Check.True(CoreDb.UseCursorAgain(TRUE, target, "oldchain"))
                SET ORDER TO TAG byamount
                OrdScope(0, 30)
                DbSetFilter("id = 99")
                DbGoTo(3)
                UPDATE chain SET amount = p.amount FROM oldchain p WHERE chain.parentid = p.id
                Check.Equal("OLDCHAIN", Alias())
                Check.Equal(3, (INT)RecNo())
                Check.Equal(30, (INT)OrdScope(0))
                Check.Equal("id = 99", DbFilter())
            ELSE
                UPDATE child SET amount = parent.amount FROM chain child INNER JOIN chain parent ON child.parentid = parent.id
            ENDIF
            Check.Equal(3, (INT)_TALLY)
            DbSelectArea("chain")
            SET ORDER TO 0
            VerifyTable(4, "UPDATE FROM reads the original amounts", FALSE, ;
                {{1, 0, 10}, {2, 1, 10}, {3, 2, 20}, {4, 3, 30}})
        }, disabled)
        RETURN

    [Theory, InlineData(TRUE, TRUE), InlineData(FALSE, TRUE), InlineData(TRUE, FALSE), InlineData(FALSE, FALSE)];
    PUBLIC METHOD UpdateMemoCursorSnapshot(disabled AS LOGIC, explicitReader AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR chain (id I, parentid I, notes M NULL)
            INSERT INTO chain VALUES (1, 0, "first")
            INSERT INTO chain VALUES (2, 1, .NULL.)
            INSERT INTO chain VALUES (3, 2, "third")
            INSERT INTO chain VALUES (4, 3, "fourth")
            IF explicitReader
                Check.True(CoreDb.UseCursorAgain(TRUE, RuntimeState.Workareas:CurrentWorkarea, "oldchain"))
                DbGoTo(3)
                UPDATE chain SET notes = p.notes FROM oldchain p WHERE chain.parentid = p.id
                Check.Equal("OLDCHAIN", Alias())
                Check.Equal(3, (INT)RecNo())
                Check.True(IsNull(FieldGet(3)))
            ELSE
                UPDATE child SET notes = parent.notes FROM chain child INNER JOIN chain parent ON child.parentid = parent.id
            ENDIF
            Check.Equal(3, (INT)_TALLY)
            DbSelectArea("chain")
            VerifyTable(4, "UPDATE FROM reads the original memos", FALSE, ;
                {{1, 0, "first"}, {2, 1, "first"}, {3, 2, NULL}, {4, 3, "third"}})
        }, disabled)
        RETURN

    [Theory, InlineData(TRUE, FALSE), InlineData(FALSE, FALSE), InlineData(FALSE, TRUE)];
    PUBLIC METHOD DuplicateCursorFailure(moveReader AS LOGIC, withMemo AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            IF withMemo
                CREATE CURSOR read_src (id I, notes M)
                INSERT INTO read_src VALUES (1, "saved")
                INDEX ON id TAG byid
            ELSE
                CREATE CURSOR read_src (id I)
                INSERT INTO read_src VALUES (1)
            ENDIF
            VAR source := RuntimeState.Workareas:CurrentWorkarea
            LOCAL reader := NULL AS IRdd
            LOCAL fail := { sender, args =>
                IF args:Type == XSharp.RDD.Enums.DbNotificationType.FileOpen
                    reader := sender
                    IF moveReader
                        VAR areas := RuntimeState.Workareas
                        Check.True(areas:MoveArea(sender, areas:FindEmptyArea(TRUE), "movedreader"))
                        RETURN
                    ENDIF
                    THROW InvalidOperationException{"Injected SQL reader failure"}
                ENDIF
            } AS XSharp.DbNotifyEventHandler
            CoreDb.Notify += fail
            TRY
                Check.ThrowsAny<Exception>({ =>
                    SELECT a.id FROM read_src a JOIN read_src b ON a.id = b.id INTO CURSOR read_result
                })
            FINALLY
                CoreDb.Notify -= fail
            END TRY
            Check.NotNull(reader)
            IF moveReader
                Check.Equal("MOVEDREADER", reader:Alias)
            ENDIF
            Check.True(((Workarea)reader):Closed)
            Check.Same(source, RuntimeState.Workareas:CurrentWorkarea)
            Check.Equal(1, RuntimeState.Workareas:OpenAliases:Count)
            Check.Equal(1, (INT)FieldGet(1))
            IF withMemo
                Check.Equal("saved", (STRING)FieldGet(2))
            ENDIF
        }, FALSE)
        RETURN

    [Theory, InlineData(TRUE), InlineData(FALSE)];
    PUBLIC METHOD AttachedSchemaChanges(temporary AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR ddl_src (id I)
            INSERT INTO ddl_src VALUES (7)
            IF temporary
                SELECT id FROM ddl_src INTO CURSOR ddl_rows READWRITE
            ELSE
                CREATE TABLE ddl_rows FREE (id I)
                INSERT INTO ddl_rows VALUES (7)
            ENDIF
            VAR writer := RuntimeState.Workareas:CurrentWorkarea
            VAR path := DBF()
            Check.True(CoreDb.UseCursorAgain(TRUE, writer, "ddl_reader"))
            VAR reader := RuntimeState.Workareas:CurrentWorkarea
            Check.ThrowsAny<Error>({ =>
                ALTER TABLE ddl_rows ADD COLUMN extra I
            })
            Check.ThrowsAny<Error>({ =>
                CREATE CURSOR ddl_rows (replacement I)
            })
            Check.ThrowsAny<Error>({ =>
                CREATE CURSOR ddl_reader (replacement I)
            })
            PRIVATE sharedPath := path
            Check.ThrowsAny<Error>({ =>
                SELECT id FROM ddl_src INTO TABLE (sharedPath)
            })
            IF !temporary
                Check.ThrowsAny<Error>({ =>
                    CREATE TABLE ddl_rows FREE (replacement I)
                })
                Check.Equal(1708u, Check.ThrowsAny<Error>({ =>
                    DROP TABLE ddl_reader
                }):SubCode)
            ENDIF
            Check.Same(writer, RuntimeState.Workareas:GetRDD(writer:Area))
            Check.Same(reader, RuntimeState.Workareas:GetRDD(reader:Area))
            Check.Equal(7, (INT)reader:GetValue(1))
            Check.Equal(!temporary, File.Exists(path))
            DbCloseArea("ddl_reader")
            DbSelectArea("ddl_rows")
            ALTER TABLE ddl_rows ADD COLUMN extra I
            Check.Equal(2, (INT)FieldPos("extra"))
        }, FALSE)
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

    [Theory, InlineData(TRUE), InlineData(FALSE)];
    PUBLIC METHOD NestedCommandPolicy(disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE TABLE policy_closed FREE (id I)
            INSERT INTO policy_closed VALUES (17)
            DbCloseArea()
            CREATE CURSOR policy_open (id I)
            INSERT INTO policy_open VALUES (1)
            VAR source := RuntimeState.Workareas:CurrentWorkarea
            VAR optionName := "XSharp.EmbeddedSql.RequireOpenAliases"
            AppContext.TryGetSwitch(optionName, OUT VAR old)
            TRY
                AppContext.SetSwitch(optionName, TRUE)
                __SqlSelectCommon("SELECT SqlCheckNestedPolicy(id) AS observed FROM policy_open INTO CURSOR policy_result")
                Check.Equal(1, (INT)FieldGet(1))
                Check.False(Used("policy_closed"))
                Check.False(Used("policy_nested"))
                Check.Equal(2, RuntimeState.Workareas:OpenAliases:Count)
                DbCloseArea()
                DbSelectArea("policy_open")
                Check.Same(source, RuntimeState.Workareas:CurrentWorkarea)
                SELECT id FROM policy_closed INTO CURSOR policy_result
                Check.Equal(17, (INT)FieldGet(1))
                Check.False(Used("policy_closed"))
            FINALLY
                AppContext.SetSwitch(optionName, old)
            END TRY
        }, disabled)
        RETURN

    [Fact];
    PUBLIC METHOD CatalogIdentity() AS VOID
        RunInEmbeddedSqlScope({ =>
            CreateRiCatalog()
            VAR original := DbcManager.ActiveDatabase
            PRIVATE absentDb := Path.Combine(SetDefault(), "missing", "cascade_catalog.dbc")
            CREATE CURSOR feed (id I)
            INSERT INTO feed VALUES (1)
            VAR missing := Check.ThrowsAny<Error>({ =>
                SELECT id FROM feed INTO TABLE unwanted DATABASE (absentDb)
            })
            Check.Equal(1u, missing:SubCode)
            Check.Contains("Database not found", missing:Message)
            missing := Check.ThrowsAny<Error>({ =>
                DROP TABLE unwanted
            })
            Check.Equal(1u, missing:SubCode)
            Check.Contains("Could not drop table", missing:Message)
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
            // Install the stock delegates. The test scope normally uses forwarding callbacks.
            RuntimeState.AutoLock := __FoxAutoLock
            RuntimeState.AutoUnLock := __FoxAutoUnLock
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
            Check.True((LOGIC)DbRecordInfo(DBRI_LOCKED))
            UPDATE owned SET id=id+10
            Check.Equal(2, (INT)_TALLY)
            Check.Equal(1, (INT)ALen(DbRLockList()))
            Check.Equal(1, (INT)DbRLockList()[1])
            GO 2
            Check.False((LOGIC)DbRecordInfo(DBRI_LOCKED))
            Check.True(DbRLock(2))
            Check.Equal(2, (INT)ALen(DbRLockList()))
            DELETE FROM owned WHERE id=11
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(2, (INT)ALen(DbRLockList()))
            Check.True(DbUnlock())
            CREATE CURSOR unrelated (id I)
            INSERT INTO unrelated VALUES (88)
            Check.ThrowsAny<Exception>({ =>
                UPDATE owned SET id=SqlFailAfterAreaSwitch(id) WHERE id=12
            })
            Check.Equal("UNRELATED", Alias())
            Check.Equal(88, (INT)FieldGet(1))
            SELECT owned
            Check.Equal(0, (INT)ALen(DbRLockList()))
            Check.True(FLock())
            UPDATE owned SET id=3 WHERE id=12
            DELETE FROM owned WHERE id=3
            Check.True((LOGIC)RuntimeState.Workareas:CurrentWorkarea:Info(DBI_ISFLOCK, NULL))
        }, FALSE)
        RETURN

    [Fact];
    PUBLIC METHOD LegacyLockCallbacks() AS VOID
        RunInEmbeddedSqlScope({ =>
            Check.True(DbCreate("legacy.dbf", {{"id","N",8,0}}, "DBF", TRUE, "legacy"))
            INSERT INTO legacy VALUES (1)
            LOCAL calls := "" AS STRING
            RuntimeState.AutoLock := { => calls += "L" }
            RuntimeState.AutoUnLock := { => calls += "U" }
            UPDATE legacy SET id=2
            Check.ThrowsAny<Error>({ =>
                UPDATE legacy SET id="bad"
            })
            DELETE FROM legacy WHERE id=2
            Check.Equal("LULULU", calls)
            RuntimeState.AutoLock := NULL
            RuntimeState.AutoUnLock := NULL
            INSERT INTO legacy VALUES (3)
            UPDATE legacy SET id=4 WHERE id=3
            Check.Equal(1, (INT)_TALLY)
            Check.Equal("LULULU", calls)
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

FUNCTION SqlFailAfterAreaSwitch(id AS INT) AS INT
    DbSelectArea("unrelated")
    THROW InvalidOperationException{"SQL callback failure"}

FUNCTION SqlMoveWriteRow(id AS INT) AS INT
    DbGoTo(2)
    RETURN id + 10

// A failed nested common command must restore the enclosing command's open-alias policy.
FUNCTION SqlCheckNestedPolicy(id AS INT) AS INT
    VAR area := RuntimeState.Workareas:CurrentWorkarea
    Check.ThrowsAny<Exception>({ => __SqlSelectCommon("SELECT id FROM policy_closed INTO CURSOR policy_nested") })
    Check.Same(area, RuntimeState.Workareas:CurrentWorkarea)
    Check.ThrowsAny<Exception>({ => __SqlSelect("SELECT id FROM policy_closed INTO CURSOR policy_nested") })
    RETURN id
