USING System
USING XSharp.RDD
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests

[Trait("Suite", "EmbeddedSQL")];
PUBLIC CLASS BufferedRecoveryTests
    [Theory, InlineData(2, 0, TRUE), InlineData(3, 0, TRUE), InlineData(4, 0, TRUE), InlineData(5, 0, TRUE), ;
        InlineData(2, 1, TRUE), InlineData(3, 1, TRUE), InlineData(4, 1, TRUE), InlineData(5, 1, TRUE), ;
        InlineData(2, 2, TRUE), InlineData(3, 2, TRUE), InlineData(4, 2, TRUE), InlineData(5, 2, TRUE), ;
        InlineData(2, 0, FALSE), InlineData(3, 0, FALSE), InlineData(4, 0, FALSE), InlineData(5, 0, FALSE)];
    PUBLIC METHOD RejectedSaveDoesNotRetry(mode AS INT, rows AS INT, shared AS LOGIC) AS VOID
        RunRecovery(mode, shared, { table =>
            REPLACE qty WITH 8, note WITH "pending"
            BEGIN USING VAR fault := DbfWriteFault{table}
                Check.False(TableUpdate(rows))
                Check.Equal(1, fault:Attempts)
                Check.False(table:IsHot)
                Check.Equal(1, FoxRecNo())
                LOCAL ARRAY errors[1]
                Check.Equal(1, (INT)AError(errors))
                Check.Equal((INT)Subcodes.ERDD_WRITE, (INT)errors[1])
            END USING
            Check.Equal("1122", (STRING)GetFldState(-1))
            Check.Equal("pending", (STRING)FieldGet(3))
            Check.Equal(1, (INT)TableRevert(TRUE))
            Check.True(DbUnlock())
            Check.True(DbGoTo(2))
            USE
            AssertStoredTable(7, "original")
        })

    [Theory, InlineData(2, FALSE), InlineData(3, FALSE), InlineData(4, FALSE), InlineData(5, FALSE), ;
        InlineData(2, TRUE), InlineData(3, TRUE), InlineData(4, TRUE), InlineData(5, TRUE)];
    PUBLIC METHOD RejectedSaveRestoresKeys(mode AS INT, retry AS LOGIC) AS VOID
        RunRecovery(mode, TRUE, { table =>
            REPLACE qty WITH 8, note WITH "pending"
            BEGIN USING VAR fault := DbfWriteFault{table, 20}
                Check.False(TableUpdate())
                Check.Equal(1, fault:Attempts)
                Check.False(table:IsHot)
            END USING
            IF retry
                BEGIN USING VAR counter := DbfWriteFault{table, 0}
                    Check.True(TableUpdate())
                    Check.Equal(1, counter:Attempts)
                END USING
                Check.Equal(0, (INT)TableRevert(TRUE))
            ELSE
                Check.True(table:Refresh())
                Check.Equal(1, (INT)TableRevert(TRUE))
            ENDIF
            USE
            AssertStoredTable(IIF(retry, 8, 7), IIF(retry, "pending", "original"))
            Check.Equal(1884u, Check.ThrowsAny<Error>((Action){ =>
                INSERT INTO sample VALUES (3, IIF(retry, 8, 7), "duplicate")
            }):SubCode)
            Check.Equal(2, (INT)RecCount())
        })

    [Theory, InlineData(2), InlineData(3)];
    PUBLIC METHOD RejectedAutomaticSaveStaysOnRow(mode AS INT) AS VOID
        RunRecovery(mode, TRUE, { table =>
            REPLACE qty WITH 8, note WITH "pending"
            BEGIN USING VAR fault := DbfWriteFault{table}
                Check.ThrowsAny<Error>((Action){ => DbGoTo(2) })
                Check.Equal(1, fault:Attempts)
                Check.False(table:IsHot)
                Check.Equal(1, FoxRecNo())
            END USING
            Check.Equal(1, (INT)TableRevert(TRUE))
            USE
            AssertStoredTable(7, "original")
        })

    PRIVATE STATIC METHOD RunRecovery(mode AS INT, shared AS LOGIC, work AS Action<DBFVFP>) AS VOID
        RunInEmbeddedSqlScope({ =>
            OpenIndexedTable(mode, shared)
            VAR table := (DBFVFP)RuntimeState.Workareas:CurrentWorkarea
            TRY
                work(table)
            FINALLY
                IF !table:Closed
                    table:Refresh()
                    TableRevert(TRUE)
                ENDIF
                DbCloseAll()
            END TRY
        }, FALSE)

    PRIVATE STATIC METHOD OpenIndexedTable(mode AS INT, shared AS LOGIC) AS VOID
        SET MULTILOCKS ON
        CREATE TABLE sample FREE (id I, qty I, note M)
        INSERT INTO sample VALUES (1, 7, "original")
        INSERT INTO sample VALUES (2, 9, "second")
        INDEX ON qty TAG byqty CANDIDATE
        INDEX ON PADR(note, 20) TAG bynote
        INDEX ON qty TAG live FOR !DELETED()
        USE
        IF shared
            USE sample SHARED
        ELSE
            USE sample EXCLUSIVE
        ENDIF
        Check.True(CursorSetProp("Buffering", mode))

    PRIVATE STATIC METHOD AssertStoredTable(qty AS INT, note AS STRING) AS VOID
        USE sample EXCLUSIVE
        Check.Equal(qty, (INT)FieldGet(2))
        Check.Equal(note, (STRING)FieldGet(3))
        FOREACH VAR tag IN <STRING>{"byqty", "live"}
            Check.True(Seek(qty, "sample", tag))
            Check.Equal(1, FoxRecNo())
            Check.False(Seek(IIF(qty == 7, 8, 7), "sample", tag))
            SET ORDER TO (tag)
            GO TOP
            Check.Equal(1, FoxRecNo())
            SKIP
            Check.Equal(2, FoxRecNo())
            SKIP
            Check.True(Eof())
        NEXT
        Check.True(Seek(note, "sample", "bynote"))
        Check.Equal(1, FoxRecNo())
        GO 1
END CLASS

END NAMESPACE
