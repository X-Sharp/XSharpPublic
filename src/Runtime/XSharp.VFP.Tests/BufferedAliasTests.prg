USING System
USING XSharp.TestSupport
USING XSharp.RDD
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests

[Trait("Suite", "EmbeddedSQL")];
CLASS BufferedAliasTests

    [Fact];
    METHOD BufferingSessionDefaults() AS VOID
        RunInEmbeddedSqlScope({ =>
            VAR previous := (INT)CursorGetProp("Buffering", 0)
            TRY
                SET MULTILOCKS ON
                Check.True(CursorSetProp("Buffering", 5, 0))
                CREATE TABLE edits FREE (id I, qty I)
                Check.Equal(1, (INT)CursorGetProp("Buffering"))
                INSERT INTO edits VALUES (1, 11)
                VAR path := (STRING)DbInfo(DBI_FULLPATH)
                CREATE CURSOR scratch (id I)
                Check.Equal(1, (INT)CursorGetProp("Buffering"))
                SELECT id FROM edits INTO CURSOR writable READWRITE
                Check.Equal(1, (INT)CursorGetProp("Buffering"))
                SELECT id FROM edits INTO TABLE tabout
                Check.Equal(1, (INT)CursorGetProp("Buffering"))
                DbSelectArea("edits")
                DbCloseArea()
                DbUseArea(TRUE, "DBFVFP", path, "edits", FALSE, FALSE)
                Check.Equal(5, (INT)CursorGetProp("Buffering"))
                Check.Equal(11, (INT)FieldGet(2))
                DbCloseArea()
                DbUseArea(TRUE, "DBFVFP", path, "edits", TRUE, FALSE)
                Check.Equal(5, (INT)CursorGetProp("Buffering"))
                DbUseArea(TRUE, "DBFVFP", path, "other", TRUE, TRUE)
                Check.Equal(5, (INT)CursorGetProp("Buffering"))
                Check.True(IsReadOnly())
                Check.ThrowsAny<Error>((Action){ => FieldPut(2, 22) })
                Check.Equal(11, (INT)FieldGet(2))
                Check.Equal("111", (STRING)GetFldState(-1))
            FINALLY
                CursorSetProp("Buffering", previous, 0)
            END TRY
        }, FALSE)

    [Fact];
    METHOD BufferingDefaultRequiresMultilocksOnUse() AS VOID
        RunInEmbeddedSqlScope({ =>
            VAR previous := (INT)CursorGetProp("Buffering", 0)
            TRY
                SET MULTILOCKS OFF
                Check.True(CursorSetProp("Buffering", 3, 0))
                CREATE TABLE edits FREE (id I)
                VAR path := (STRING)DbInfo(DBI_FULLPATH)
                DbCloseArea()
                INSERT INTO edits VALUES (1)
                Check.Equal(1, (INT)CursorGetProp("Buffering", "edits"))
                DbSelectArea("edits")
                DbCloseArea()
                Check.Equal(1589u, Check.ThrowsAny<Error>((Action){ => DbUseArea(TRUE, "DBFVFP", path, "edits", TRUE, FALSE) }):SubCode)
                Check.False(Used("edits"))
                SET MULTILOCKS ON
                DbUseArea(TRUE, "DBFVFP", path, "edits", TRUE, FALSE)
                Check.Equal(3, (INT)CursorGetProp("Buffering"))
            FINALLY
                CursorSetProp("Buffering", previous, 0)
            END TRY
        }, FALSE)
END CLASS

END NAMESPACE
