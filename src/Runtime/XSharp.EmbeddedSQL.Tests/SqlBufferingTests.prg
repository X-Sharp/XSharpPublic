USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.EmbeddedSQL.Tests

CLASS SqlBufferingTests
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
            Check.Equal(-1, FoxRecNo())
            SELECT qty FROM edits ORDER BY id INTO CURSOR got
            Check.Equal(2, (INT)RecCount())
            Check.Equal(11, (INT)FieldGet(1))
            Check.Equal(-1, FoxRecNo("edits"))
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
            SELECT OLDVAL("qty") AS prior, CURVAL("qty") AS stored FROM edits WITH (BUFFERING = .T.) ;
                WHERE qty = 22 INTO CURSOR got
            Check.Equal(11, (INT)FieldGet(1))
            Check.Equal(11, (INT)FieldGet(2))
            DbSelectArea("edits")
            Check.Equal(-1, FoxRecNo())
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
END CLASS
END NAMESPACE
