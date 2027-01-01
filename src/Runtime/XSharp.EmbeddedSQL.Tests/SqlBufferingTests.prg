USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests

CLASS SqlBufferingTests
    [Theory, InlineData(3, FALSE), InlineData(3, TRUE), InlineData(5, FALSE), InlineData(5, TRUE)];
    PUBLIC METHOD BufferedWriteRejectionKeepsPhysicalKeys(mode AS INT, disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE edits FREE (id I, qty I)
            INSERT INTO edits VALUES (1, 7)
            INSERT INTO edits VALUES (2, 9)
            INDEX ON qty TAG byqty CANDIDATE
            USE
            USE edits SHARED
            Check.True(CursorSetProp("Buffering", mode))
            IF mode == 3
                GO 1
                REPLACE qty WITH 8
            ELSE
                UPDATE edits SET qty = 8 WHERE id = 1
            ENDIF
            VAR table := (XSharp.RDD.DBFVFP)RuntimeState.Workareas:CurrentWorkarea
            TRY
                BEGIN USING VAR fault := DbfWriteFault{table}
                    IF mode == 3
                        _TALLY := 77
                        Check.ThrowsAny<Error>((System.Action){ =>
                            UPDATE edits SET qty = 99 WHERE id = 2
                        })
                        Check.Equal(77, (INT)_TALLY)
                    ELSE
                        Check.False(TableUpdate(1))
                    ENDIF
                    Check.Equal(1, fault:Attempts)
                    Check.False(table:IsHot)
                END USING
                Check.Equal(1, (INT)TableRevert(TRUE))
                Check.True(CursorSetProp("Buffering", 1))
                SELECT id FROM edits WHERE qty = 7 INTO CURSOR got
                Check.Equal(1, (INT)RecCount())
                Check.Equal(1, (INT)FieldGet(1))
                SELECT id FROM edits WHERE qty = 8 INTO CURSOR got
                Check.Equal(0, (INT)RecCount())
                DbSelectArea("edits")
                GO 2
                Check.Equal(9, (INT)FieldGet(2))
            FINALLY
                DbSelectArea("edits")
                table:Refresh()
                IF (INT)CursorGetProp("Buffering") > 1
                    TableRevert(TRUE)
                ENDIF
            END TRY
        }, disabled)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingSources(disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            INSERT INTO edits VALUES (2, 22)
            SET MULTILOCKS ON
            SET SQLBUFFERING OFF
            Check.True(MakeTransactable())
            Check.True(CursorSetProp("Buffering", 5))
            UPDATE edits SET qty = 91 WHERE id = 1
            UPDATE edits SET qty = qty + 1 WHERE qty = 91
            Check.Equal(1, (INT)_TALLY)
            INSERT INTO edits VALUES (3, 33)
            Check.Equal(-1, RecNo())
            SELECT qty FROM edits ORDER BY id INTO CURSOR got
            Check.Equal(2, (INT)RecCount())
            Check.Equal(11, (INT)FieldGet(1))
            Check.Equal(-1, RecNo("edits"))
            SELECT qty FROM edits WITH (BUFFERING = .T.) ORDER BY id INTO CURSOR got
            Check.Equal(3, (INT)RecCount())
            Check.Equal(92, (INT)FieldGet(1))
            SELECT q.qty FROM (SELECT qty FROM edits WITH (BUFFERING = .T.) WHERE id = 1) q ;
                UNION ALL SELECT qty FROM edits WITH (BUFFERING = .F.) WHERE id = 1 ;
                ORDER BY qty INTO CURSOR got
            Check.Equal(2, (INT)RecCount())
            Check.Equal(11, (INT)FieldGet(1))
            SKIP
            Check.Equal(92, (INT)FieldGet(1))
            SELECT a.qty AS stored, b.qty AS pending FROM edits a WITH (BUFFERING = .F.) ;
                JOIN edits b WITH (BUFFERING = .T.) ON a.id = b.id ORDER BY a.id INTO CURSOR got
            Check.Equal(2, (INT)RecCount())
            Check.Equal(11, (INT)FieldGet(1))
            Check.Equal(92, (INT)FieldGet(2))
            DbSelectArea("edits")
            BEGIN TRANSACTION
                Check.True(TableUpdate(1))
                UPDATE edits SET qty = 93 WHERE id = 1
                SET SQLBUFFERING ON
                SELECT qty FROM edits WHERE id = 1 INTO CURSOR got
                Check.Equal(93, (INT)FieldGet(1))
                SELECT qty FROM edits WITH (BUFFERING = .F.) WHERE id = 1 INTO CURSOR got
                Check.Equal(92, (INT)FieldGet(1))
            ROLLBACK
            DbSelectArea("edits")
            Check.Equal(2, TableRevert(TRUE))
            SET SQLBUFFERING OFF
        }, disabled)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD PhysicalWriteTarget(disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE edits FREE (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            INSERT INTO edits VALUES (2, 22)
            DbCloseArea()
            USE edits SHARED ALIAS writer
            Check.True(CursorSetProp("Buffering", 5))
            FieldPut(2, 99)
            CREATE CURSOR caller (id I)
            UPDATE edits SET qty = qty + 1 WHERE edits.id = 1
            Check.Equal(1, (INT)_TALLY)
            Check.Equal("CALLER", Alias())
            INSERT INTO edits VALUES (3, 33)
            Check.Equal("CALLER", Alias())
            DELETE FROM edits WHERE id = 2
            Check.Equal(1, (INT)_TALLY)
            Check.Equal("CALLER", Alias())
            Check.False(Used("edits"))
            DbSelectArea("writer")
            GO 2
            Check.True(Deleted())

            // Reads by file name still see submitted rows, even with SQLBUFFERING ON.
            SET SQLBUFFERING ON
            SELECT qty FROM edits WHERE id = 1 INTO CURSOR diskrows NOFILTER
            Check.Equal(11, (INT)FieldGet(1))
            SELECT qty FROM writer WHERE id = 1 INTO CURSOR staged NOFILTER
            Check.Equal(100, (INT)FieldGet(1))
            Check.Equal(3, TableRevert(TRUE, "writer"))
            DbCloseArea("writer")
            USE edits EXCLUSIVE
            Check.Equal(2, (INT)RecCount())
            Check.Equal(11, (INT)FieldGet(2))
            GO 2
            Check.False(Deleted())
        }, disabled)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD PhysicalWriteDuringRead(disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE edits FREE (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            PRIVATE tablePath := DBF()
            DbCloseArea()
            USE (tablePath) SHARED ALIAS writer
            Check.True(CursorSetProp("Buffering", 5))
            SELECT SqlUpdateDuringFileRead(qty) AS saved FROM (tablePath) INTO CURSOR got NOFILTER
            Check.Equal(11, (INT)FieldGet(1))
            Check.Equal(2, RuntimeState.Workareas:OpenAliases:Count)
            DbSelectArea("writer")
            Check.Equal(22, (INT)FieldGet(2))
            Check.Equal(1, TableRevert(TRUE))
        }, disabled)

    [Theory, InlineData(2, 8), InlineData(8, 2)];
    METHOD PhysicalWriteOrder(firstArea AS INT, lastArea AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE edits FREE (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            DbCloseArea()
            CREATE CURSOR caller (id I)
            USE edits IN (firstArea) SHARED ALIAS writer
            USE edits AGAIN IN (lastArea) SHARED ALIAS other
            Check.True(CursorSetProp("Buffering", 5, "writer"))
            Check.True(CursorSetProp("Buffering", 5, "other"))
            DbSelectArea("writer")
            UPDATE edits SET qty = 22 WHERE id = 1
            Check.Equal("WRITER", Alias())
            Check.Equal(0, TableRevert(TRUE, "writer"))
            Check.Equal(1, TableRevert(TRUE, "other"))
            DbCloseArea("other")
            UPDATE edits SET qty = 33 WHERE id = 1
            Check.Equal(1, TableRevert(TRUE, "writer"))
            Check.False(Used("edits"))
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD PhysicalReadOnlyTarget(exactAlias AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE edits FREE (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            DbCloseArea()
            IF exactAlias
                USE edits SHARED
            ELSE
                USE edits SHARED ALIAS writer
            ENDIF
            Check.True(CursorSetProp("Buffering", 5))
            VAR original := Alias()
            USE edits AGAIN IN 0 SHARED ALIAS reader NOUPDATE
            IF exactAlias
                UPDATE edits SET qty = 33 WHERE id = 1
                Check.Equal(33, (INT)FieldGet(2))
                Check.Equal(1, TableRevert(TRUE))
            ELSE
                Check.Equal(111u, Check.ThrowsAny<Error>((System.Action){ =>
                    UPDATE edits SET qty = 33 WHERE id = 1
                }):SubCode)
            ENDIF
            Check.Equal(111u, Check.ThrowsAny<Error>((System.Action){ =>
                UPDATE 'edits.dbf' SET qty = 44 WHERE id = 9
            }):SubCode)
            Check.Equal(111u, Check.ThrowsAny<Error>((System.Action){ =>
                INSERT INTO (DBF()) VALUES (2, 22)
            }):SubCode)
            Check.Equal(111u, Check.ThrowsAny<Error>((System.Action){ =>
                DELETE FROM reader WHERE id = 9
            }):SubCode)
            Check.Equal(original, Alias())
            Check.Equal(2, RuntimeState.Workareas:OpenAliases:Count)
            Check.Equal(0, TableRevert(TRUE))
            DbCloseArea("reader")
            DbCloseArea()
            USE edits EXCLUSIVE
            Check.Equal(1, (INT)RecCount())
            Check.Equal(11, (INT)FieldGet(2))
            Check.False(Deleted())
        }, FALSE)

    [Fact];
    METHOD PhysicalWritePaths() AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            VAR folder := System.IO.Path.Combine(SetDefault(), "second")
            System.IO.Directory.CreateDirectory(folder)
            PRIVATE targetPath := System.IO.Path.Combine(folder, "edits.dbf")
            CREATE TABLE (targetPath) FREE (id I)
            INSERT INTO edits VALUES (1)
            DbCloseArea()
            USE (targetPath) SHARED ALIAS writer
            Check.True(CursorSetProp("Buffering", 5))
            SetPath(folder)
            UPDATE edits SET id = 2 WHERE id = 1
            Check.Equal(2, (INT)FieldGet(1))
            Check.Equal(1, TableRevert(TRUE))
            SetPath("")
            CREATE TABLE edits FREE (id I)
            INSERT INTO edits VALUES (7)
            UPDATE (targetPath) SET id = 3 WHERE id = 1
            Check.Equal(7, (INT)FieldGet(1))
            Check.Equal(1, TableRevert(TRUE, "writer"))
        }, FALSE)

    [Fact];
    METHOD PhysicalWriteCatalog() AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CreateRiCatalog()
            CREATE TABLE edits (id I)
            INSERT INTO edits VALUES (1)
            VAR tablePath := DBF()
            DbCloseArea()
            Check.True(__VFPRenameTable("edits", "inventory"))
            USE (tablePath) SHARED ALIAS writer
            Check.True(CursorSetProp("Buffering", 5))
            UPDATE inventory SET id = 2 WHERE id = 1
            INSERT INTO cascade_catalog!inventory (id) VALUES (3)
            Check.False(Used("inventory"))
            Check.Equal("WRITER", Alias())
            Check.Equal(2, TableRevert(TRUE))
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingSessionRead(disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            SET SQLBUFFERING ON
            CREATE TABLE edits FREE (qty I)
            INSERT INTO edits VALUES (20)
            Check.True(CursorSetProp("Buffering", 5))
            FieldPut(1, 21)
            VAR child := XSharp.RDD.DataSession{"child"}
            VAR parent := RuntimeState.SetDataSession(child)
            TRY
                SET SQLBUFFERING OFF
            FINALLY
                RuntimeState.SetDataSession(parent)
                XSharp.RDD.DataSession.Close(child)
            END TRY
            SELECT qty FROM edits INTO CURSOR got
            Check.Equal(21, (INT)FieldGet(1))
            SELECT qty FROM edits WITH (BUFFERING = .F.) INTO CURSOR got
            Check.Equal(20, (INT)FieldGet(1))
            Check.Equal(1, TableRevert(TRUE, "edits"))
        }, disabled)

    [Theory, InlineData(2), InlineData(3)];
    METHOD BufferingRowRead(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            FieldPut(2, 99)
            SELECT qty FROM edits WITH (BUFFERING = .F.) INTO CURSOR got
            Check.Equal(11, (INT)FieldGet(1))
            Check.Equal(11, (INT)CurVal("qty", "edits"))
            SELECT qty FROM edits WITH (BUFFERING = .T.) INTO CURSOR got
            Check.Equal(99, (INT)FieldGet(1))
            Check.Equal(99, (INT)CurVal("qty", "edits"))
        }, FALSE)

    [Fact];
    METHOD BufferingDeleteAndSchema() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            INSERT INTO edits VALUES (2, 22)
            SET MULTILOCKS ON
            SET DELETED ON
            SET SQLBUFFERING OFF
            Check.True(CursorSetProp("Buffering", 5))
            DELETE FROM edits WHERE id = 1
            Check.Equal(1, (INT)_TALLY)
            SELECT id FROM edits WHERE id IN (SELECT id FROM edits WITH (BUFFERING = .T.)) INTO CURSOR got
            Check.Equal(1, (INT)RecCount())
            Check.Equal(2, (INT)FieldGet(1))
            SELECT id FROM edits INTO CURSOR got
            Check.Equal(2, (INT)RecCount())
            DbSelectArea("edits")
            Check.Throws<Error>((System.Action){ =>
                ALTER TABLE edits ADD COLUMN extra I
            })
            Check.Equal(2, (INT)FCount())
            Check.Equal(1, TableRevert(TRUE))
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingCascade(deleting AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CreateRiCatalog()
            CREATE TABLE masters (id I PRIMARY KEY)
            INSERT INTO masters VALUES (1)
            CREATE TABLE children (pid I REFERENCES masters, qty I)
            INSERT INTO children VALUES (1, 11)
            INSERT INTO children VALUES (1, 22)
            XSharp.RDD.DbcManager.ActiveDatabase:FindTable("children"):Relations[0]:RIInfo := "CCR"
            SELECT masters
            EnableRiTable("masters")
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5, "children"))
            Check.True(CursorSetProp("Buffering", 5, "masters"))
            SELECT children
            GO 2
            FieldPut(2, 45)
            SELECT masters
            IF deleting
                DbDelete()
            ELSE
                FieldPut(1, 9)
            ENDIF
            Check.False(TableUpdate())
            SELECT children
            Check.Equal(45, (INT)FieldGet(2))
            Check.Equal(1, TableRevert())
            GO TOP
            Check.False(Deleted())
            Check.Equal(1, (INT)FieldGet(1))
            Check.True(TableUpdate(0, FALSE, "masters"))
            GO TOP
            Check.Equal(deleting, Deleted())
            Check.Equal(IIF(deleting, 1, 9), (INT)FieldGet(1))
            Check.Equal(0, (INT)GetNextModified(0))
        }, FALSE)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingSnapshotValues(disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I AUTOINC NEXTVALUE 10 STEP 3, qty I, note M)
            INSERT INTO edits (qty, note) VALUES (11, 'old')
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            FieldPut(2, 22)
            FieldPut(3, "new")
            INSERT INTO edits (qty, note) VALUES (33, 'append')
            SELECT id, qty FROM edits WITH (BUFFERING = .F.) INTO CURSOR got
            Check.Equal(1, (INT)RecCount())
            Check.Equal(10, (INT)FieldGet(1))
            Check.Equal(11, (INT)FieldGet(2))
            SELECT qty, RECNO() AS rn, RECNO()+1 AS plusone, RECNO("edits") AS saved, ;
                GETFLDSTATE(2) AS state, note FROM edits WITH (BUFFERING = .T.) ORDER BY qty INTO CURSOR got
            Check.Equal(2, (INT)RecCount())
            Check.Equal(22, (INT)FieldGet(1))
            Check.Equal(1, (INT)FieldGet(2))
            Check.Equal(-1, (INT)FieldGet(4))
            Check.Equal(2, (INT)FieldGet(5))
            Check.Equal("new", (STRING)FieldGet(6))
            SKIP
            Check.Equal(-1, (INT)FieldGet(2))
            Check.Equal(0, (INT)FieldGet(3))
            Check.Equal(4, (INT)FieldGet(5))
            SELECT qty FROM edits WITH (BUFFERING = .T.) WHERE RECNO() < 0 INTO CURSOR got
            Check.Equal(1, (INT)RecCount())
            Check.Equal(33, (INT)FieldGet(1))
            SELECT OLDVAL("qty") AS prior, CURVAL("qty") AS stored FROM edits WITH (BUFFERING = .T.) ;
                WHERE qty = 22 INTO CURSOR got
            Check.Equal(11, (INT)FieldGet(1))
            Check.Equal(11, (INT)FieldGet(2))
            DbSelectArea("edits")
            Check.Equal(-1, RecNo())
            Check.True(TableUpdate(1))
            GO BOTTOM
            Check.Equal(13, (INT)FieldGet(1))
        }, disabled)


    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingDmlSources(disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR dest (id I, qty I)
            INSERT INTO dest VALUES (1, 10)
            INSERT INTO dest VALUES (2, 20)
            INSERT INTO dest VALUES (3, 30)
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            INSERT INTO edits VALUES (2, 22)
            SET MULTILOCKS ON
            SET SQLBUFFERING OFF
            Check.True(CursorSetProp("Buffering", 5))
            UPDATE edits SET qty = 91 WHERE id = 1
            INSERT INTO edits VALUES (3, 33)
            UPDATE dest SET qty = edits.qty FROM edits WHERE dest.id = edits.id
            Check.Equal(2, (INT)_TALLY)
            DbSelectArea("dest")
            GO TOP
            Check.Equal(11, (INT)FieldGet(2))
            GO BOTTOM
            Check.Equal(30, (INT)FieldGet(2))
            SET SQLBUFFERING ON
            UPDATE dest SET qty = edits.qty FROM edits WHERE dest.id = edits.id
            Check.Equal(3, (INT)_TALLY)
            GO BOTTOM
            Check.Equal(33, (INT)FieldGet(2))
            SET SQLBUFFERING OFF
            DELETE dest FROM edits WHERE dest.id = edits.id AND edits.qty <> 11
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(2, TableRevert(TRUE, "edits"))
        }, disabled)

    [Theory, InlineData(2), InlineData(3)];
    METHOD BufferingMixedRowReaders(mode AS INT) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", mode))
            FieldPut(2, 99)
            SELECT a.qty AS stored, b.qty AS changed FROM edits a WITH (BUFFERING = .F.) ;
                JOIN edits b WITH (BUFFERING = .T.) ON a.id = b.id INTO CURSOR got
            Check.Equal(99, (INT)FieldGet(1))
            Check.Equal(99, (INT)FieldGet(2))
            Check.Equal(0, TableRevert(FALSE, "edits"))
        }, FALSE)

    PRIVATE STATIC METHOD WithBufferedTarget(mode AS INT, disabled AS LOGIC, work AS System.Action) AS VOID
        FOREACH VAR optimize IN <LOGIC>{FALSE, TRUE}
            RunInEmbeddedSqlScope({ =>
                VAR saved := RuntimeState.Optimize
                TRY
                    RuntimeState.Optimize := optimize
                    SET DELETED OFF
                    SET MULTILOCKS ON
                    CREATE CURSOR edits (id I, qty I)
                    INSERT INTO edits VALUES (1, 11)
                    INSERT INTO edits VALUES (2, 22)
                    INSERT INTO edits VALUES (3, 33)
                    INDEX ON id TAG byid
                    IF !optimize
                        SET ORDER TO 0
                    ENDIF
                    GO BOTTOM
                    Check.True(CursorSetProp("Buffering", mode))
                    work()
                FINALLY
                    RuntimeState.Optimize := saved
                END TRY
            }, disabled)
        NEXT
        RETURN

    [Fact];
    METHOD BufferingTargetCountBoundary() AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I)
            INSERT INTO edits VALUES (1)
            INSERT INTO edits VALUES (2)
            VAR count := (INT)RecCount()
            INSERT INTO edits VALUES (3)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            // A concurrent append can enter the index between the initial count and the probe.
            VAR candidates := XSharp.Data.RecordBitmap{}
            candidates:SetMatchState(1, XSharp.Data.RecordBitmap.RecordMatchState.Match)
            candidates:SetMatchState(3, XSharp.Data.RecordBitmap.RecordMatchState.Match)
            VAR matcherType := TYPEOF(XSharp.Parsers.SQLParser):Assembly:GetType("XSharp.Data.Sql.SqlDmlTargetMatcher", TRUE)
            VAR flags := System.Reflection.BindingFlags.Instance | System.Reflection.BindingFlags.NonPublic
            VAR target := RuntimeState.Workareas:GetRDD(RuntimeState.CurrentWorkarea)
            VAR matcher := System.Activator.CreateInstance(matcherType, flags, NULL, ;
                <OBJECT>{target, count, NULL, NULL, NULL, candidates, FALSE}, NULL)
            VAR advance := matcherType:GetMethod("MoveNext", flags)
            Check.True((LOGIC)advance:Invoke(matcher, NULL))
            Check.False((LOGIC)advance:Invoke(matcher, NULL))
            Check.Equal(1, RecNo())
        }, FALSE)

    [Theory, InlineData(2, FALSE), InlineData(2, TRUE), InlineData(3, FALSE), InlineData(3, TRUE)];
    METHOD BufferingRowTargets(mode AS INT, disabled AS LOGIC) AS VOID
        WithBufferedTarget(mode, disabled, { =>
            UPDATE edits SET qty = 98 WHERE id = 2
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(2, RecNo())
            Check.Equal("112", (STRING)GetFldState(-1))
            Check.Equal(1, TableRevert(TRUE))
            Check.Equal(22, (INT)FieldGet(2))
            DELETE FROM edits WHERE id = 2
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(2, RecNo())
            Check.True(Deleted())
            Check.Equal(1, TableRevert(TRUE))
            Check.False(Deleted())

            // A miss still submits the previous row and preserves its position.
            FieldPut(1, 4)
            DELETE FROM edits WHERE id = 2
            Check.Equal(0, (INT)_TALLY)
            Check.Equal(2, RecNo())
            Check.Equal(0, TableRevert(TRUE))
            FieldPut(2, 44)
            UPDATE t SET qty = 98 FROM edits t WHERE t.id = 9
            Check.Equal(0, (INT)_TALLY)
            Check.Equal(2, RecNo())
            Check.Equal(0, TableRevert(TRUE))
            UPDATE edits SET qty = 77 WHERE id >= 3
            Check.Equal(2, (INT)_TALLY)
            Check.Equal(3, RecNo())
            Check.Equal(1, TableRevert(TRUE))
            GO 2
            Check.Equal(77, (INT)FieldGet(2))

            // A subquery reading the submitted view sees edits made before this statement.
            GO 3
            FieldPut(2, 99)
            UPDATE edits SET qty = (SELECT MAX(qty) FROM edits WITH (BUFFERING = .F.)) WHERE id = 3
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(99, (INT)FieldGet(2))
            Check.Equal(1, TableRevert(TRUE))
            Check.Equal(3, RecNo())
            FieldPut(2, 66)
            Check.Equal(66, (INT)FieldGet(2))
            Check.Equal("112", (STRING)GetFldState(-1))
            DELETE FROM edits WHERE id IN (SELECT id FROM edits WITH (BUFFERING = .F.) WHERE qty = 66)
            Check.Equal(3, RecNo())
            Check.Equal(66, (INT)CurVal("qty"))
            Check.Equal("211", (STRING)GetFldState(-1))
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(1, TableRevert(TRUE))

            FieldPut(2, 55)
            Check.ThrowsAny<Error>((System.Action){ =>
                UPDATE edits SET qty = 98 WHERE missingId = 1
            })
            Check.Equal(0, TableRevert(TRUE))
            Check.Equal(55, (INT)FieldGet(2))

            // Without a matching index the scan submits the changed row on its way to the end.
            UPDATE edits SET qty = 88 WHERE qty = 11
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(3, RecNo())
            Check.Equal(0, TableRevert(TRUE))
        })

    [Theory, InlineData(2, FALSE), InlineData(2, TRUE), InlineData(3, FALSE), InlineData(3, TRUE)];
    METHOD BufferingJoinedTargets(mode AS INT, disabled AS LOGIC) AS VOID
        WithBufferedTarget(mode, disabled, { =>
            SET SQLBUFFERING OFF
            GO 2
            FieldPut(2, 99)
            UPDATE a SET qty = b.qty FROM edits a, edits b WHERE a.id = 1 AND b.id = 2
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(1, RecNo())
            Check.Equal(99, (INT)FieldGet(2))
            Check.Equal("112", (STRING)GetFldState(-1))
            Check.Equal(1, TableRevert(TRUE))
            Check.Equal(11, (INT)FieldGet(2))
            DELETE a FROM edits a, edits b WHERE a.id = 1 AND b.qty = 99
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(1, RecNo())
            Check.Equal("211", (STRING)GetFldState(-1))
            Check.Equal(1, TableRevert(TRUE))
            GO 2
            FieldPut(2, 77)
            UPDATE a SET qty = b.qty FROM edits a, edits b WHERE a.id = 9 AND b.id = 2
            Check.Equal(0, (INT)_TALLY)
            Check.Equal(2, RecNo())
            Check.Equal(0, TableRevert(TRUE))

            CREATE CURSOR feed (id I, qty I)
            INSERT INTO feed VALUES (2, 92)
            INSERT INTO feed VALUES (2, 93)
            DbSelectArea("edits")
            UPDATE edits SET qty = feed.qty FROM feed WHERE edits.id = feed.id AND edits.id = 2
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(2, RecNo())
            Check.Equal(92, (INT)FieldGet(2))
            Check.Equal(1, TableRevert(TRUE))
            // A rejected last candidate still submits the preceding write.
            UPDATE edits SET qty = feed.qty FROM feed WHERE edits.id = feed.id AND edits.id >= 2
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(3, RecNo())
            Check.Equal(0, TableRevert(TRUE))
        })

    [Theory, InlineData(2, FALSE), InlineData(2, TRUE), InlineData(3, FALSE), InlineData(3, TRUE)];
    METHOD BufferingJoinRestrictions(mode AS INT, disabled AS LOGIC) AS VOID
        WithBufferedTarget(mode, disabled, { =>
            CREATE CURSOR feed (id I, qty I)
            INSERT INTO feed VALUES (1, 91)
            INSERT INTO feed VALUES (2, 92)
            INDEX ON id TAG byid
            DbSelectArea("edits")
            GO 2
            UPDATE a SET qty = b.qty FROM edits a INNER JOIN feed b ON a.id = b.id AND a.id = 9
            Check.Equal(0, (INT)_TALLY)
            Check.Equal(2, RecNo())
            UPDATE a SET qty = b.qty FROM edits a INNER JOIN feed b ON a.id = b.id AND a.id = 1
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(1, RecNo())
            Check.Equal(91, (INT)FieldGet(2))
            Check.Equal("112", (STRING)GetFldState(-1))
            Check.Equal(1, TableRevert(TRUE))
            Check.Equal(11, (INT)FieldGet(2))
            UPDATE a SET qty = 77 FROM edits a INNER JOIN feed b ON a.id = b.id AND a.id = 1 WHERE a.id <= 2
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(1, RecNo())
            Check.Equal(1, TableRevert(TRUE))

            // Without a target index restriction the scan submits the changed row.
            UPDATE a SET qty = 77 FROM edits a INNER JOIN feed b ON a.id = b.id AND a.qty = 11
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(3, RecNo())
            Check.Equal(0, TableRevert(TRUE))
            UPDATE a SET qty = 78 FROM edits a INNER JOIN feed b ON a.id = b.id AND b.id = 1
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(3, RecNo())
            Check.Equal(0, TableRevert(TRUE))
            UPDATE a SET qty = 79 FROM edits a INNER JOIN feed b ON a.id = b.id AND (a.id = 1 OR a.id = 2)
            Check.Equal(2, (INT)_TALLY)
            Check.Equal(2, RecNo())
            Check.Equal(1, TableRevert(TRUE))
            UPDATE a SET qty = 80 FROM edits a INNER JOIN feed b ON a.id = b.id AND (a.id = 1 OR b.id = 2)
            Check.Equal(2, (INT)_TALLY)
            Check.Equal(3, RecNo())
            Check.Equal(0, TableRevert(TRUE))
            UPDATE a SET qty = 81 FROM edits a LEFT JOIN feed b ON a.id = b.id AND a.id = 1
            Check.Equal(3, (INT)_TALLY)
            Check.Equal(3, RecNo())
            Check.Equal(1, TableRevert(TRUE))
        })

    [Theory, InlineData(4, FALSE), InlineData(4, TRUE), InlineData(5, FALSE), InlineData(5, TRUE)];
    METHOD BufferingJoinPendingKeys(mode AS INT, disabled AS LOGIC) AS VOID
        WithBufferedTarget(mode, disabled, { =>
            CREATE CURSOR feed (id I, qty I)
            INSERT INTO feed VALUES (2, 82)
            INSERT INTO feed VALUES (4, 84)
            INSERT INTO feed VALUES (5, 85)
            DbSelectArea("edits")
            GO 2
            FieldPut(1, 4)
            INSERT INTO edits VALUES (5, 55)
            UPDATE a SET qty = b.qty FROM edits a INNER JOIN feed b ON a.id = b.id AND a.id = 2
            Check.Equal(0, (INT)_TALLY)
            UPDATE a SET qty = b.qty FROM edits a INNER JOIN feed b ON a.id = b.id AND a.id >= 4
            Check.Equal(2, (INT)_TALLY)
            Check.Equal(-1, RecNo())
            Check.Equal(85, (INT)FieldGet(2))
            GO 2
            Check.Equal(84, (INT)FieldGet(2))
            Check.Equal(2, TableRevert(TRUE))
            Check.Equal(2, (INT)FieldGet(1))
        })

    [Theory, InlineData(2, FALSE), InlineData(2, TRUE), InlineData(3, FALSE), InlineData(3, TRUE)];
    METHOD BufferingSubqueryTargets(mode AS INT, disabled AS LOGIC) AS VOID
        WithBufferedTarget(mode, disabled, { =>
            CREATE CURSOR feed (id I, qty I)
            INSERT INTO feed VALUES (1, 91)
            INSERT INTO feed VALUES (2, 92)
            DbSelectArea("edits")
            UPDATE edits SET qty = (SELECT MAX(qty) FROM feed) WHERE id = 1
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(1, RecNo())
            Check.Equal(92, (INT)FieldGet(2))
            Check.Equal(1, TableRevert(TRUE))
            UPDATE edits SET qty = 88 WHERE id = 1 AND id IN (SELECT id FROM feed)
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(1, RecNo())
            Check.Equal("112", (STRING)GetFldState(-1))
            Check.Equal(1, TableRevert(TRUE))
            UPDATE edits SET qty = 88 WHERE id = 2 AND id IN (SELECT id FROM feed WHERE feed.id = edits.id)
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(2, RecNo())
            Check.Equal(1, TableRevert(TRUE))
            DELETE FROM edits WHERE id = 1 AND id IN (SELECT id FROM feed)
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(1, RecNo())
            Check.Equal("211", (STRING)GetFldState(-1))
            Check.Equal(1, TableRevert(TRUE))
        })

    [Theory, InlineData(2, FALSE), InlineData(3, TRUE), InlineData(4, FALSE), InlineData(5, TRUE)];
    METHOD BufferingDmlPreflight(mode AS INT, disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE CURSOR edits (id I, qty I, CHECK qty <> 77 ERROR "bad")
            INSERT INTO edits VALUES (1, 11)
            INSERT INTO edits VALUES (2, 22)
            GO 1
            Check.True(CursorSetProp("Buffering", mode))
            FieldPut(2, 55)
            Check.Equal(12u, Check.ThrowsAny<Error>((System.Action){ =>
                INSERT INTO edits (id, missing) VALUES (3, 33)
            }):SubCode)
            Check.Equal(IIF(mode < 4, 0, 1), TableRevert(TRUE))
            FieldPut(2, 66)
            Check.Equal(94u, Check.ThrowsAny<Error>((System.Action){ =>
                INSERT INTO edits (id, qty) VALUES (3)
            }):SubCode)
            Check.Equal(IIF(mode < 4, 0, 1), TableRevert(TRUE))
            Check.Equal(IIF(mode < 4, 66, 11), (INT)FieldGet(2))

            // The previous edit fails first, including before binding errors.
            FieldPut(2, 77)
            CREATE CURSOR caller (marker I)
            LOCAL oneRow := {3, 33} AS ARRAY
            VAR item := CreateObject("Empty")
            AddProperty(item, "id", 3)
            _TALLY := 7
            Check.Equal(1583u, Check.ThrowsAny<Error>((System.Action){ =>
                INSERT INTO edits VALUES (3, 33)
            }):SubCode)
            Check.Equal(1583u, Check.ThrowsAny<Error>((System.Action){ =>
                INSERT INTO edits FROM ARRAY oneRow
            }):SubCode)
            Check.Equal(1583u, Check.ThrowsAny<Error>((System.Action){ =>
                INSERT INTO edits FROM NAME item
            }):SubCode)
            Check.Equal(1583u, Check.ThrowsAny<Error>((System.Action){ =>
                INSERT INTO edits FROM MEMVAR
            }):SubCode)
            Check.Equal(1583u, Check.ThrowsAny<Error>((System.Action){ =>
                INSERT INTO edits (id, missing) SELECT id, qty FROM edits
            }):SubCode)
            Check.Equal(1583u, Check.ThrowsAny<Error>((System.Action){ =>
                UPDATE edits SET qty = 22 WHERE missing = 1
            }):SubCode)
            Check.Equal(1583u, Check.ThrowsAny<Error>((System.Action){ =>
                DELETE FROM edits WHERE missing = 1
            }):SubCode)
            Check.Equal(7, (INT)_TALLY)
            Check.Equal("CALLER", Alias())
            DbSelectArea("edits")
            Check.Equal(2, (INT)RecCount())
            Check.Equal(1, RecNo())
            Check.Equal(77, (INT)FieldGet(2))
            Check.Equal("112", (STRING)GetFldState(-1))
            Check.Equal(1, TableRevert(TRUE))
        }, disabled)

    [Theory, InlineData(2, FALSE), InlineData(3, TRUE), InlineData(4, FALSE), InlineData(5, TRUE)];
    METHOD BufferingBatchRejection(mode AS INT, disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE CURSOR feed (id I, qty I)
            INSERT INTO feed VALUES (3, 33)
            INSERT INTO feed VALUES (4, 77)
            CREATE CURSOR edits (id I UNIQUE, qty I, CHECK qty <> 77 ERROR "bad")
            INSERT INTO edits VALUES (1, 11)
            INSERT INTO edits VALUES (2, 22)
            GO 1
            Check.True(CursorSetProp("Buffering", mode))
            FieldPut(2, 15)
            Check.Equal(1583u, Check.ThrowsAny<Error>((System.Action){ =>
                INSERT INTO edits SELECT id, qty FROM feed ORDER BY id
            }):SubCode)
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(IIF(mode < 4, 3, -1), RecNo())
            Check.Equal(33, (INT)FieldGet(2))
            Check.Equal(IIF(mode < 4, 0, 2), TableRevert(TRUE))
            Check.Equal(1884u, Check.ThrowsAny<Error>((System.Action){ =>
                INSERT INTO edits SELECT 2, qty FROM feed WHERE id = 3
            }):SubCode)
            Check.Equal(0, (INT)_TALLY)
            Check.Equal(IIF(mode < 4, 3, 2), RecNo())
            Check.Equal(0, TableRevert(TRUE))

            LOCAL batch := {{6, 66}, {7, 77}, {8, 88}} AS ARRAY
            Check.Equal(1583u, Check.ThrowsAny<Error>((System.Action){ =>
                INSERT INTO edits FROM ARRAY batch
            }):SubCode)
            Check.Equal(2, (INT)_TALLY)
            Check.True(Eof())
            Check.Equal(IIF(mode < 4, 0, 1), TableRevert(TRUE))
            LOCAL oneRow := {7, 77} AS ARRAY
            INSERT INTO edits FROM ARRAY oneRow
            Check.Equal(77, (INT)FieldGet(2))
            Check.Equal(1, TableRevert(TRUE))
        }, disabled)

    [Theory, InlineData(2, FALSE), InlineData(3, TRUE), InlineData(4, FALSE), InlineData(5, TRUE)];
    METHOD BufferingInsertSelect(mode AS INT, disabled AS LOGIC) AS VOID
        WithBufferedTarget(mode, disabled, { =>
            GO 2
            FieldPut(2, 99)
            INSERT INTO edits (id, qty) SELECT 4, qty FROM edits WITH (BUFFERING = .F.) WHERE id = 2
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(IIF(mode < 4, 4, -1), RecNo())
            Check.Equal(IIF(mode < 4, 99, 22), (INT)FieldGet(2))
            Check.Equal(IIF(mode < 4, "111", "344"), (STRING)GetFldState(-1))
            Check.Equal(IIF(mode < 4, 0, 2), TableRevert(TRUE))
            IF mode < 4
                CREATE CURSOR feed (id I, qty I NULL)
                INSERT INTO feed VALUES (5, 55)
                INSERT INTO feed VALUES (6, 66)
                DbSelectArea("edits")
                FieldPut(2, 45)
                Check.ThrowsAny<Error>((System.Action){ =>
                    INSERT INTO edits (id, missing) SELECT id, qty FROM feed
                })
                Check.Equal(0, TableRevert(TRUE))
                FieldPut(2, 44)
                INSERT INTO edits SELECT id, qty FROM feed WHERE id = 9
                Check.Equal(0, (INT)_TALLY)
                Check.Equal(4, RecNo())
                Check.Equal(0, TableRevert(TRUE))
                INSERT INTO edits SELECT id, qty FROM feed
                Check.Equal(2, (INT)_TALLY)
                Check.Equal(6, RecNo())
                Check.Equal(0, TableRevert(TRUE))
                INSERT INTO edits VALUES (7, 77)
                Check.Equal(1, TableRevert(TRUE))
                INSERT INTO feed VALUES (8, .NULL.)
                Check.ThrowsAny<Error>((System.Action){ =>
                    INSERT INTO edits SELECT id, qty FROM feed WHERE id > 5 ORDER BY id
                })
                Check.Equal(1, (INT)_TALLY)
                Check.Equal(66, (INT)FieldGet(2))
                Check.Equal(0, TableRevert(TRUE))
            ENDIF
        })

    [Theory, InlineData(4, FALSE), InlineData(4, TRUE), InlineData(5, FALSE), InlineData(5, TRUE)];
    METHOD BufferingTableTargets(mode AS INT, disabled AS LOGIC) AS VOID
        WithBufferedTarget(mode, disabled, { =>
            FieldPut(1, 2)
            GO 1
            UPDATE edits SET qty = 98 WHERE id = 2
            Check.Equal(2, (INT)_TALLY)
            Check.Equal(3, RecNo())
            Check.Equal(98, (INT)FieldGet(2))
            DELETE FROM edits WHERE id = 3
            Check.Equal(0, (INT)_TALLY)
            Check.Equal(3, RecNo())
            Check.Equal(2, TableRevert(TRUE))

            GO 1
            FieldPut(2, 99)
            GO 3
            UPDATE edits SET qty = 88 WHERE id = 2
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(2, RecNo())
            Check.Equal(1, TableRevert())
            DELETE FROM edits WHERE id = 9
            Check.Equal(0, (INT)_TALLY)
            Check.Equal(1, RecNo())
            Check.Equal(1, TableRevert())

            INSERT INTO edits VALUES (4, 44)
            UPDATE edits SET qty = 98 WHERE id = 2
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(-1, RecNo())
            Check.Equal("344", (STRING)GetFldState(-1))
            DELETE FROM edits WHERE id = 4
            Check.Equal(1, (INT)_TALLY)
            Check.Equal(-1, RecNo())
            Check.True(Deleted())
            Check.Equal(2, TableRevert(TRUE))
        })

    [Theory, InlineData(2, FALSE), InlineData(3, TRUE), InlineData(5, FALSE), InlineData(5, TRUE)];
    METHOD BufferingNestedReaders(mode AS INT, disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            SET MULTILOCKS ON
            SET SQLBUFFERING OFF
            Check.True(CursorSetProp("Buffering", mode))
            FieldPut(2, 22)
            SELECT a.qty, (SELECT MAX(qty) FROM edits WITH (BUFFERING = .T.)) AS q2 ;
                FROM edits a WITH (BUFFERING = .F.) INTO CURSOR got
            Check.Equal(IIF(mode < 4, 22, 11), (INT)FieldGet(1))
            Check.Equal(22, (INT)FieldGet(2))
            Check.Equal(IIF(mode < 4, 0, 1), TableRevert(TRUE, "edits"))
            DbSelectArea("edits")
            FieldPut(2, 33)
            SELECT a.qty FROM edits a WITH (BUFFERING = .F.) ;
                WHERE a.qty IN (SELECT qty FROM edits WITH (BUFFERING = .T.)) INTO CURSOR got
            Check.Equal(IIF(mode < 4, 1, 0), (INT)RecCount())
            Check.Equal(IIF(mode < 4, 0, 1), TableRevert(TRUE, "edits"))
            DbSelectArea("edits")
            FieldPut(2, 44)
            SET SQLBUFFERING ON
            SELECT a.qty FROM edits a WITH (BUFFERING = .F.) ;
                WHERE EXISTS (SELECT * FROM edits b WHERE b.qty = a.qty) INTO CURSOR got
            Check.Equal(IIF(mode < 4, 1, 0), (INT)RecCount())
            Check.Equal(IIF(mode < 4, 0, 1), TableRevert(TRUE, "edits"))
            DbSelectArea("edits")
            FieldPut(2, 55)
            SELECT a.qty FROM edits a WITH (BUFFERING = .F.) ;
                WHERE a.qty IN (SELECT qty FROM (SELECT qty FROM edits WITH (BUFFERING = .T.)) b) INTO CURSOR got
            Check.Equal(IIF(mode < 4, 1, 0), (INT)RecCount())
            Check.Equal(IIF(mode < 4, 0, 1), TableRevert(TRUE, "edits"))
            DbSelectArea("edits")
            FieldPut(2, 66)
            TRY
                DifferentialTests.Calls := System.Collections.Generic.List<INT>{}
                SELECT a.qty FROM edits a WITH (BUFFERING = .F.) ;
                    WHERE a.qty IN (SELECT qty FROM edits WITH (BUFFERING = SqlParityProbe(1) < 0)) INTO CURSOR got
                Check.Equal(1, DifferentialTests.Calls:Count)
            FINALLY
                DifferentialTests.Calls := NULL
            END TRY
            Check.Equal(IIF(mode < 4, 55, 11), (INT)FieldGet(1))
            Check.Equal(1, TableRevert(TRUE, "edits"))
        }, disabled)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingIndependentReaders(disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I)
            INSERT INTO edits VALUES (1, 11)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 3))
            FieldPut(2, 22)
            SELECT qty FROM edits WITH (BUFFERING = .F.) ;
                UNION ALL SELECT qty FROM edits WITH (BUFFERING = .T.) INTO CURSOR got
            Check.Equal(11, (INT)FieldGet(1))
            SKIP
            Check.Equal(22, (INT)FieldGet(1))
            DbSelectArea("edits")
            FieldPut(2, 33)
            SELECT a.qty, b.qty AS q2 FROM (SELECT id, qty FROM edits WITH (BUFFERING = .F.)) a ;
                JOIN edits b WITH (BUFFERING = .T.) ON a.id = b.id INTO CURSOR got
            Check.Equal(22, (INT)FieldGet(1))
            Check.Equal(33, (INT)FieldGet(2))
        }, disabled)

    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingUpdateRuleError(disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            CREATE CURSOR edits (id I, qty I, CHECK qty <> 77 ERROR "bad")
            INSERT INTO edits VALUES (1, 11)
            INSERT INTO edits VALUES (2, 22)
            SET MULTILOCKS ON
            Check.True(CursorSetProp("Buffering", 5))
            VAR failure := Check.ThrowsAny<Error>((System.Action){ =>
                UPDATE edits SET qty = 77 WHERE id = 1
            })
            Check.Equal(1583u, failure:SubCode)
            Check.Equal(1, TableRevert(TRUE))
            GO TOP
            Check.Equal(11, (INT)FieldGet(2))
            LOCAL ARRAY errors[1]
            Check.Equal(1, (INT)AError(errors))
            Check.Equal(1583, (INT)errors[1])
            Check.Equal("bad", (STRING)errors[2])
            Check.Equal((INT)Select("edits"), (INT)errors[4])
        }, disabled)
    [Theory, InlineData(FALSE), InlineData(TRUE)];
    METHOD BufferingSharedAppendCandidates(disabled AS LOGIC) AS VOID
        RunInEmbeddedSqlScope({ =>
            SET MULTILOCKS ON
            CREATE TABLE sample FREE (id I, qty I)
            INSERT INTO sample VALUES (1, 10)
            INSERT INTO sample VALUES (2, 20)
            INDEX ON id TAG byid
            USE
            USE sample SHARED ALIAS edits
            Check.True(CursorSetProp("Buffering", 5))
            DbAppend()
            REPLACE id WITH 77, qty WITH 7
            GO 1
            USE sample AGAIN IN 0 SHARED ALIAS writer
            DbSelectArea("writer")
            DbAppend()
            REPLACE id WITH 78, qty WITH 8
            DbUnlock()
            DbSelectArea("edits")
            VAR slots := System.Collections.Generic.List<DWORD>{}
            ((XSharp.RDD.DBFVFP)RuntimeState.Workareas:CurrentWorkarea):VisitPendingRecords({ record => slots:Add(record) })
            Check.Single(slots)
            Check.Contains(4u, slots)
            Check.Equal(1, RecNo())
            UPDATE edits SET qty = qty + 10 WHERE id >= 70
            Check.Equal(2, (INT)_Tally)
            Check.Equal(-1, (INT)GetNextModified(3))
            Check.True(TableUpdate(1))
            GO 3
            Check.Equal(78, (INT)FieldGet(1))
            Check.Equal(18, (INT)FieldGet(2))
            GO 4
            Check.Equal(77, (INT)FieldGet(1))
            Check.Equal(17, (INT)FieldGet(2))
        }, disabled)

END CLASS
END NAMESPACE

FUNCTION SqlUpdateDuringFileRead(qty AS INT) AS INT
    UPDATE edits SET qty = 22 WHERE id = 1
    RETURN qty
