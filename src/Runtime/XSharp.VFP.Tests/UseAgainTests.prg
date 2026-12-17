USING System
USING System.IO
USING XSharp.RDD
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests

    [Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS UseAgainTests
        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD IndependentReaders(writable AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR seed (id I, label C(10))
                INSERT INTO seed VALUES (1, "one")
                INSERT INTO seed VALUES (2, "two")
                IF writable
                    SELECT id, label AS LongDisplayLabel FROM seed INTO CURSOR original READWRITE
                ELSE
                    SELECT id, label AS LongDisplayLabel FROM seed INTO CURSOR original NOFILTER
                ENDIF
                VAR path := DBF()
                VAR originalArea := VoDbGetSelect()
                DbSetFilter("id = 2")
                DbGoTop()
                USE (path) AGAIN IN 0 ALIAS firstreader NOUPDATE
                Check.NotEqual(originalArea, VoDbGetSelect())
                Check.True(IsExclusive())
                Check.True(IsReadOnly())
                Check.Equal(!writable, IsReadOnly("original"))
                Check.Equal(path, DBF())
                Check.Equal("LONGDISPLAYLABEL", FieldName(2))
                Check.Equal(2, (INT)FieldPos("LongDisplayLabel"))
                Check.Equal("one", ((STRING)FieldGet(2)):TrimEnd())
                Check.Equal(2, (INT)RuntimeState.Workareas:GetRDD(originalArea):RecNo)
                Check.True(String.IsNullOrEmpty(DbFilter()))
                DbSetFilter("id = 1")
                USE (path) AGAIN IN 0 ALIAS secondreader NOUPDATE
                DbGoBottom()
                Check.Equal(2, (INT)FieldGet(1))
                Check.False(File.Exists(path))
                IF writable
                    DbSelectArea("original")
                    FieldPut(2, "changed")
                    DbSelectArea("secondreader")
                    Check.Equal("changed", ((STRING)FieldGet(2)):TrimEnd())
                ENDIF
                DbCloseArea("original")
                DbSelectArea("firstreader")
                DbGoBottom()
                Check.Equal(1, (INT)FieldGet(1))
                DbCloseArea("secondreader")
                USE (path) AGAIN IN 0 ALIAS thirdreader NOUPDATE
                DbGoBottom()
                Check.Equal(2, (INT)FieldGet(1))
                Check.False(File.Exists(path))
                DbCloseArea("firstreader")
                DbCloseArea("thirdreader")
                Check.False(File.Exists(path))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD SharedTableMarkedTemporary() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE shared_rows FREE (id I)
                VAR path := DBF()
                DbCloseArea()
                Check.True(DbUseArea(TRUE, "DBFVFP", path, "shared_rows", TRUE, FALSE))
                RuntimeState.Workareas:CurrentWorkarea:Info(DBI_ISTEMPORARY, TRUE)
                USE (path) AGAIN IN 0 ALIAS otherrows
                Check.False(IsExclusive())
                Check.False(IsReadOnly())
                DbCloseArea()
                DbCloseArea("shared_rows")
                Check.False(File.Exists(path))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD ReaderSurvivesReplacement() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR original (id I)
                INSERT INTO original VALUES (7)
                VAR path := DBF()
                USE (path) AGAIN IN 0 ALIAS oldrows NOUPDATE
                SELECT id + 10 AS id FROM original INTO CURSOR original READWRITE
                Check.Equal(17, (INT)FieldGet(1))
                Check.NotEqual(path, DBF())
                DbSelectArea("oldrows")
                Check.Equal(7, (INT)FieldGet(1))
                Check.True(File.Exists(path))
                DbCloseArea()
                Check.False(File.Exists(path))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD InvalidReaderLeavesOriginalOpen() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR original (id I)
                INSERT INTO original VALUES (11)
                VAR path := DBF()
                VAR source := RuntimeState.Workareas:CurrentWorkarea
                Check.ThrowsAny<Error>({ =>
                    USE (path) AGAIN IN 0 ALIAS original NOUPDATE
                })
                Check.ThrowsAny<Error>({ =>
                    USE (path) AGAIN IN 0 ALIAS writer
                })
                Check.ThrowsAny<Error>({ =>
                    USE (path) AGAIN ALIAS reader NOUPDATE
                })
                Check.Same(source, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(11, (INT)FieldGet(1))
                Check.Equal(1, RuntimeState.Workareas:OpenAliases:Count)
            }, FALSE)
            RETURN
    END CLASS
END NAMESPACE
