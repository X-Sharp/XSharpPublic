USING System
USING System.IO
USING XSharp.RDD
USING XSharp.RDD.Support
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests

    [Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS UseAgainTests
        [Theory, InlineData(TRUE, TRUE), InlineData(FALSE, TRUE), InlineData(TRUE, FALSE), InlineData(FALSE, FALSE)];
        PUBLIC METHOD IndependentReaders(writable AS LOGIC, withMemo AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                IF withMemo
                    CREATE CURSOR seed (id I, label M)
                ELSE
                    CREATE CURSOR seed (id I, label C(10))
                ENDIF
                INSERT INTO seed VALUES (1, "one")
                INSERT INTO seed VALUES (2, "two")
                IF writable
                    SELECT id, label AS LongDisplayLabel FROM seed INTO CURSOR original READWRITE
                ELSE
                    SELECT id, label AS LongDisplayLabel FROM seed INTO CURSOR original NOFILTER
                ENDIF
                VAR path := DBF()
                VAR memoPath := System.IO.Path.ChangeExtension(path, ".fpt")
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
                Check.Equal(withMemo, File.Exists(path))
                Check.Equal(withMemo, File.Exists(memoPath))
                Check.ThrowsAny<Error>({ =>
                    UPDATE secondreader SET LongDisplayLabel = "blocked"
                })
                DbGoTop()
                Check.Equal("one", ((STRING)FieldGet(2)):TrimEnd())
                DbGoBottom()
                Check.Equal("two", ((STRING)FieldGet(2)):TrimEnd())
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
                Check.Equal("one", ((STRING)FieldGet(2)):TrimEnd())
                DbCloseArea("secondreader")
                USE (path) AGAIN IN 0 ALIAS thirdreader NOUPDATE
                DbGoBottom()
                Check.Equal(2, (INT)FieldGet(1))
                Check.Equal(IIF(writable, "changed", "two"), ((STRING)FieldGet(2)):TrimEnd())
                Check.Equal(withMemo, File.Exists(path))
                DbCloseArea("firstreader")
                Check.Equal(withMemo, File.Exists(memoPath))
                DbCloseArea("thirdreader")
                Check.False(File.Exists(path))
                Check.False(File.Exists(memoPath))
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD IndexedReaders(writable AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR seed (id I, code C(5))
                INSERT INTO seed VALUES (2, "zulu")
                INSERT INTO seed VALUES (1, "alpha")
                INSERT INTO seed VALUES (3, "beta")
                IF writable
                    SELECT * FROM seed INTO CURSOR original READWRITE
                ELSE
                    SELECT * FROM seed INTO CURSOR original NOFILTER
                ENDIF
                VAR path := DBF()
                VAR indexPath := System.IO.Path.ChangeExtension(path, ".cdx")
                VAR info := DbOrderCreateInfo{}{Order := "byid", Expression := "id", Candidate := TRUE}
                Check.True(RuntimeState.Workareas:CurrentWorkarea:OrderCreate(info))
                INDEX ON Upper(code) TAG bycode FOR id > 1 .AND. !Deleted()
                SET ORDER TO TAG byid
                Check.True(Candidate())
                OrdDescend("byid",, TRUE)
                DbSetFilter("id > 1")
                DbGoTop()
                Check.Equal(3, (INT)FieldGet(1))

                USE (path) AGAIN IN 0 ALIAS firstreader NOUPDATE
                Check.True(IsReadOnly())
                Check.Equal(2, (INT)OrdCount())
                Check.Equal(0, (INT)OrdNumber())
                Check.Equal(2, (INT)FieldGet(1))
                SET ORDER TO TAG byid
                Check.True(Candidate())
                DbGoTop()
                Check.Equal(1, (INT)FieldGet(1))
                USE (path) AGAIN IN 0 ALIAS secondreader NOUPDATE
                SET ORDER TO TAG bycode
                Check.False(DbSeek("ALPHA"))
                Check.True(DbSeek("BETA"))
                DbSelectArea("original")
                Check.Equal("BYID", (STRING)OrdName())
                Check.True(OrdDescend("byid"))
                Check.Equal(3, (INT)FieldGet(1))
                IF writable
                    FieldPut(2, "gamma")
                    DbCommit()
                    DbSelectArea("secondreader")
                    Check.False(DbSeek("BETA"))
                    Check.True(DbSeek("GAMMA"))
                    DbSelectArea("original")
                    DbDelete()
                    DbCommit()
                    DbSelectArea("secondreader")
                    Check.False(DbSeek("GAMMA"))
                    DbSelectArea("original")
                    DbRecall()
                    DbCommit()
                    DbSelectArea("secondreader")
                    Check.True(DbSeek("GAMMA"))
                ENDIF
                DbCloseArea("original")
                DbSelectArea("firstreader")
                Check.Equal(1, (INT)FieldGet(1))
                DbSkip()
                Check.Equal(2, (INT)FieldGet(1))
                DbCloseArea()
                DbSelectArea("secondreader")
                DbGoTop()
                Check.Equal(3, (INT)FieldGet(1))
                USE (path) AGAIN IN 0 ALIAS thirdreader NOUPDATE
                Check.Equal(0, (INT)OrdNumber())
                Check.True(Seek(3, "thirdreader", "byid"))
                Check.Equal(IIF(writable, "gamma", "beta"), ((STRING)FieldGet(2)):TrimEnd())
                Check.False(File.Exists(indexPath))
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

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD ReaderSurvivesReplacement(withMemo AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                IF withMemo
                    CREATE CURSOR original (id I, notes M)
                ELSE
                    CREATE CURSOR original (id I, notes C(12))
                ENDIF
                INSERT INTO original VALUES (7, "saved")
                VAR path := DBF()
                VAR memoPath := System.IO.Path.ChangeExtension(path, ".fpt")
                USE (path) AGAIN IN 0 ALIAS oldrows NOUPDATE
                SELECT id + 10 AS id, notes FROM original INTO CURSOR original READWRITE
                Check.Equal(17, (INT)FieldGet(1))
                Check.NotEqual(path, DBF())
                Check.Equal(withMemo, File.Exists(DBF()))
                FieldPut(2, "replacement")
                DbSelectArea("oldrows")
                Check.Equal(7, (INT)FieldGet(1))
                Check.Equal("saved", ((STRING)FieldGet(2)):TrimEnd())
                Check.True(File.Exists(path))
                Check.Equal(withMemo, File.Exists(memoPath))
                DbCloseArea()
                Check.False(File.Exists(path))
                Check.False(File.Exists(memoPath))
                DbSelectArea("original")
                Check.Equal("replacement", ((STRING)FieldGet(2)):TrimEnd())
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
