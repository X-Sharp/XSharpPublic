USING System
USING System.IO
USING XSharp.RDD
USING XSharp.RDD.Support
USING XSharp.TestSupport
USING Xunit
USING Check := Xunit.Assert
#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests

    [Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS UseAgainTests
        [Fact];
        PUBLIC METHOD UseHonorsTheDefaultDriver AS VOID
            VAR dbfPath := Path.Combine(Path.GetTempPath(), Guid.NewGuid():ToString("N") + ".dbf")
            VAR previousDriver := RddSetDefault("DBFCDX")
            VAR previousArea := VoDbGetSelect()
            TRY
                Check.True(DbCreate(dbfPath, {{"ID", "N", 5, 0}}, "DBFCDX"))
                USE (dbfPath) IN 0 ALIAS drivercheck
                DbSelectArea("drivercheck")
                Check.Equal("DBFCDX", RddName())
            FINALLY
                IF Used("drivercheck")
                    USE IN drivercheck
                ENDIF
                DbSelectArea(previousArea)
                RddSetDefault(previousDriver)
                File.Delete(dbfPath)
            END TRY

        [Theory, InlineData(FALSE, FALSE), InlineData(FALSE, TRUE), InlineData(TRUE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD SharedAgain(sourceReadOnly AS LOGIC, noUpdate AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE edits FREE (id I, qty I)
                INSERT INTO edits VALUES (1, 11)
                DbCloseArea()
                IF sourceReadOnly
                    USE edits SHARED NOUPDATE
                ELSE
                    USE edits SHARED
                ENDIF
                SET MULTILOCKS ON
                Check.True(CursorSetProp("Buffering", 5))
                IF noUpdate
                    USE edits AGAIN IN 0 SHARED ALIAS other NOUPDATE
                ELSE
                    USE edits AGAIN IN 0 SHARED ALIAS other
                ENDIF
                Check.Equal("EDITS", Alias())
                Check.Equal(5, (INT)CursorGetProp("Buffering"))
                Check.Equal(sourceReadOnly, IsReadOnly())
                Check.Equal(sourceReadOnly .OR. noUpdate, IsReadOnly("other"))
                IF !sourceReadOnly
                    REPLACE qty WITH 99
                    Check.Equal(1, TableRevert(TRUE))
                ENDIF
                DbSelectArea("other")
                Check.False(IsExclusive())
                IF sourceReadOnly .OR. noUpdate
                    Check.ThrowsAny<Error>((Action){ => FieldPut(2, 88) })
                    Check.ThrowsAny<Error>({ =>
                        UPDATE other SET qty = 88 WHERE id = 1
                    })
                ENDIF
                Check.Equal(11, (INT)FieldGet(2))
                DbCloseArea()
                DbCloseArea("edits")
                USE edits EXCLUSIVE
                Check.Equal(11, (INT)FieldGet(2))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD UseInKeepsSelection() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE indexedrows FREE (id I)
                INDEX ON id TAG byid
                DbCloseArea()
                CREATE CURSOR caller (id I)
                VAR source := RuntimeState.Workareas:CurrentWorkarea
                USE indexedrows IN 8 SHARED NOUPDATE ORDER TAG byid DESCENDING
                Check.Same(source, RuntimeState.Workareas:CurrentWorkarea)
                DbSelectArea("indexedrows")
                Check.Equal(8, (INT)VoDbGetSelect())
                Check.True(IsReadOnly())
                Check.Equal("BYID", (STRING)OrdName())
                Check.True(OrdDescend("byid"))
                DbCloseArea()
                DbSelectArea("caller")
                Check.ThrowsAny<Error>({ =>
                    USE missing IN 8 SHARED
                })
                Check.Same(source, RuntimeState.Workareas:CurrentWorkarea)
                Check.ThrowsAny<Error>({ =>
                    USE indexedrows IN 0 SHARED ORDER TAG (FailingOrder())
                })
                Check.Same(source, RuntimeState.Workareas:CurrentWorkarea)
                DbCloseArea("indexedrows")

                // The original command set the order after this call returned.
                Check.True(DbUseAreaFox(0, "indexedrows", "LEGACY", TRUE, FALSE, FALSE, FALSE, ;
                    FALSE, FALSE, FALSE, NIL, NIL, NIL))
                Check.Equal("LEGACY", Alias())
            }, FALSE)
            RETURN

        PRIVATE STATIC METHOD FailingOrder() AS STRING
            Check.Equal("INDEXEDROWS", Alias())
            THROW Error{"Injected ORDER failure"}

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
                Check.Equal(originalArea, VoDbGetSelect())
                DbSelectArea("firstreader")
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
                DbSelectArea("secondreader")
                DbGoBottom()
                Check.Equal(2, (INT)FieldGet(1))
                Check.False(File.Exists(path))
                Check.False(File.Exists(memoPath))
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
                DbSelectArea("thirdreader")
                DbGoBottom()
                Check.Equal(2, (INT)FieldGet(1))
                Check.Equal(IIF(writable, "changed", "two"), ((STRING)FieldGet(2)):TrimEnd())
                Check.False(File.Exists(memoPath))
                IF withMemo
                    Check.IsAssignableFrom<FileStream>(DbInfo(DBI_MEMOSTREAM))
                ENDIF
                Check.False(File.Exists(path))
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
                DbSelectArea("firstreader")
                Check.True(IsReadOnly())
                Check.Equal(2, (INT)OrdCount())
                Check.Equal(0, (INT)OrdNumber())
                Check.Equal(2, (INT)FieldGet(1))
                SET ORDER TO TAG byid
                Check.True(Candidate())
                DbGoTop()
                Check.Equal(1, (INT)FieldGet(1))
                USE (path) AGAIN IN 0 ALIAS secondreader NOUPDATE
                DbSelectArea("secondreader")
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
                DbSelectArea("thirdreader")
                Check.Equal(0, (INT)OrdNumber())
                Check.True(Seek(3, "thirdreader", "byid"))
                Check.Equal(IIF(writable, "gamma", "beta"), ((STRING)FieldGet(2)):TrimEnd())
                Check.False(File.Exists(indexPath))
                Check.False(File.Exists(path))
            }, FALSE)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD MultipleIndexFiles(structural AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE original FREE (id I, code C(5))
                INSERT INTO original VALUES (2, "beta")
                INSERT INTO original VALUES (1, "alpha")
                IF structural
                    INDEX ON id TAG byid
                ENDIF
                INDEX ON id TAG lookup OF numbers.cdx ADDITIVE
                INDEX ON code TAG lookup OF codes.cdx ADDITIVE
                INDEX ON id * 2 TAG doubled OF weights.cdx ADDITIVE
                VAR tablePath := DBF()
                VAR codePath := Path.Combine(SetDefault(), "codes.cdx")
                VAR count := IIF(structural, 4, 3)
                Check.Equal(count, BagCount())

                USE (tablePath) AGAIN IN 0 ALIAS firstreader NOUPDATE INDEX NUMBERS, (codePath), weights.cdx
                DbSelectArea("firstreader")
                Check.Equal(count, BagCount())
                Check.Equal(0, (INT)OrdNumber())
                Check.Equal(2, (INT)FieldGet(1))
                Check.True(DbSetOrder("lookup", "numbers"))
                Check.True(DbSeek(1))

                USE (tablePath) AGAIN IN 0 ALIAS secondreader NOUPDATE INDEX numbers, codes, weights ORDER TAG lookup OF codes
                DbSelectArea("secondreader")
                Check.Equal(count - 1, (INT)OrdNumber())
                Check.True(DbSeek("beta"))
                Check.Equal(2, (INT)FieldGet(1))
                DbSelectArea("firstreader")
                Check.Equal(count - 2, (INT)OrdNumber())
                Check.Equal(1, (INT)FieldGet(1))
                DbSelectArea("original")
                Check.Equal("DOUBLED", (STRING)OrdName())
                Check.True(DbSeek(4))
                DbCloseArea("firstreader")
                DbCloseArea("secondreader")
                DbCloseArea()

                // Ordinary USE evaluates each INDEX expression after opening the previous file.
                USE (tablePath) EXCLUSIVE INDEX (IIF(Used(), "numbers.cdx", "missing.cdx")), ;
                    (IIF(BagCount() == count - 2, "codes.cdx", "missing.cdx")), weights ORDER TAG doubled
                Check.Equal(count, BagCount())
                Check.True(DbSeek(2))
                Check.Equal(1, (INT)FieldGet(1))
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD FixedIndexListAllowsChangingOrder() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR original (id I)
                INSERT INTO original VALUES (1)
                VAR indexPath := Path.Combine(SetDefault(), "numbers.cdx")
                INDEX ON id TAG byid OF (indexPath)
                VAR tablePath := DBF()
                USE (tablePath) AGAIN IN 0 ALIAS reader NOUPDATE INDEX (indexPath) ORDER TAG byid
                DbSelectArea("reader")
                SET INDEX TO
                Check.NotNull(RuntimeState.LastRddError)
                RuntimeState.LastRddError := NULL
                Check.Equal("BYID", (STRING)OrdName())
                SET ORDER TO 0
                Check.Equal(0, (INT)OrdNumber())
                Check.Equal(1, BagCount())
                DbSelectArea("original")
                Check.Equal("BYID", (STRING)OrdName())
                Check.True(DbSeek(1))
                DbCloseArea("reader")
                SET INDEX TO
                Check.Equal(0, BagCount())
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD MismatchedIndexListLeavesOriginalOpen() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE original FREE (id I)
                INSERT INTO original VALUES (1)
                INDEX ON id TAG byid
                INDEX ON id + 1 TAG plusone OF extraone.cdx ADDITIVE
                INDEX ON id + 2 TAG plustwo OF extratwo.cdx ADDITIVE
                VAR source := RuntimeState.Workareas:CurrentWorkarea
                Check.ThrowsAny<Error>({ =>
                    USE original AGAIN IN 0 ALIAS reader NOUPDATE INDEX extraone ORDER TAG byid
                })
                Check.ThrowsAny<Error>({ =>
                    USE original AGAIN IN 0 ALIAS reader NOUPDATE INDEX extratwo, extraone
                })
                Check.ThrowsAny<Error>({ =>
                    USE original AGAIN IN 0 ALIAS reader NOUPDATE INDEX extraone, extraone
                })
                Check.ThrowsAny<Error>({ =>
                    USE original AGAIN IN 0 ALIAS reader NOUPDATE INDEX extraone, extratwo, missing
                })
                Check.ThrowsAny<Error>({ =>
                    USE original AGAIN IN 0 ALIAS reader NOUPDATE INDEX original, extraone, extratwo
                })
                Check.ThrowsAny<Error>({ =>
                    USE original AGAIN IN 0 ALIAS reader NOUPDATE INDEX extraone, (Path.Combine(SetDefault(), "other", "extratwo.cdx"))
                })
                Check.Same(source, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(1, RuntimeState.Workareas:OpenAliases:Count)
                Check.Equal(3, BagCount())
                Check.Equal("PLUSTWO", (STRING)OrdName())
                USE original AGAIN IN 0 ALIAS reader NOUPDATE INDEX extraone, extratwo
                DbSelectArea("reader")
                Check.Equal(0, (INT)OrdNumber())
                Check.Equal(3, BagCount())
            }, FALSE)
            RETURN

        [Theory, InlineData("DBF"), InlineData("DBFCDX"), InlineData("DBFVFP")];
        PUBLIC METHOD ExclusiveFreeTableReaders(driver AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR tablePath := Path.Combine(SetDefault(), "regular.dbf")
                Check.True(DbCreate(tablePath, {{"ID", "N", 8, 0}}, driver, TRUE, "regular"))
                DbAppend()
                FieldPut(1, 11)
                USE regular AGAIN IN 0 ALIAS firstreader NOUPDATE
                DbSelectArea("firstreader")
                Check.Equal(driver, RddName())
                Check.True(IsExclusive())
                Check.True(IsReadOnly())
                Check.False(IsReadOnly("regular"))
                Check.Equal(11, (INT)FieldGet(1))
                DbSelectArea("regular")
                FieldPut(1, 22)
                DbCloseArea()
                USE (tablePath) AGAIN IN 0 NOUPDATE
                DbSelectArea("regular")
                Check.Equal(driver, RddName())
                Check.True(IsReadOnly())
                Check.Equal(22, (INT)FieldGet(1))
                DbCloseArea("firstreader")
                DbCloseArea()
                Check.True(File.Exists(tablePath))
                Check.True(DbUseArea(TRUE, driver, tablePath, "regular", FALSE, TRUE))
                USE (tablePath) AGAIN IN 0 ALIAS secondreader NOUPDATE
                DbSelectArea("secondreader")
                Check.True(IsReadOnly("regular"))
                Check.True(IsReadOnly())
                Check.Equal(22, (INT)FieldGet(1))
            }, FALSE)
            RETURN

        PRIVATE STATIC METHOD OpenTransactionReader(temporary AS LOGIC) AS STRING
            IF temporary
                CREATE CURSOR original (id I, notes M)
            ELSE
                CREATE TABLE original FREE (id I, notes M)
            ENDIF
            INSERT INTO original VALUES (1, "saved")
            INDEX ON id TAG byid
            VAR tablePath := DBF()
            USE (tablePath) AGAIN IN 0 ALIAS firstreader NOUPDATE
            DbSelectArea("firstreader")
            Check.False(IsTransactable())
            Check.True(MakeTransactable())
            Check.True(IsTransactable())
            Check.True(IsTransactable("original"))
            DbSelectArea("original")
            DbGoTop()
            RETURN tablePath

        PRIVATE STATIC METHOD CheckTableFiles(tablePath AS STRING, present AS LOGIC) AS VOID
            Check.Equal(present, File.Exists(tablePath))
            Check.Equal(present, File.Exists(Path.ChangeExtension(tablePath, ".fpt")))
            Check.Equal(present, File.Exists(Path.ChangeExtension(tablePath, ".cdx")))
            RETURN

        [Theory, InlineData(TRUE, TRUE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE), InlineData(FALSE, FALSE)];
        PUBLIC METHOD TransactionReaderSurvivesWriterClose(temporary AS LOGIC, commitChanges AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR tablePath := OpenTransactionReader(temporary)
                BEGIN TRANSACTION
                    FieldPut(1, 2)
                    FieldPut(2, "staged")
                    Check.True(DbCloseArea("original"))
                    USE (tablePath) AGAIN IN 0 ALIAS secondreader NOUPDATE
                    DbSelectArea("secondreader")
                    Check.True(IsExclusive())
                    Check.True(IsReadOnly())
                    Check.True(IsTransactable())
                    SET ORDER TO TAG byid
                    Check.True(DbSeek(2))
                    Check.Equal("staged", (STRING)FieldGet(2))
                    Check.True(DbCloseArea("firstreader"))

                    Check.True(DbUseArea(TRUE, "DBFVFP", tablePath, "reopened", FALSE, FALSE))
                    Check.False(IsReadOnly())
                    Check.True(IsTransactable())
                    FieldPut(2, "reopened")
                    Check.True(DbCloseArea("reopened"))
                    DbSelectArea("secondreader")
                    Check.Equal("reopened", (STRING)FieldGet(2))
                IF commitChanges
                    END TRANSACTION
                ELSE
                    ROLLBACK
                ENDIF
                Check.True(IsReadOnly())
                Check.True(IsTransactable())
                Check.True(DbSeek(IIF(commitChanges, 2, 1)))
                Check.Equal(IIF(commitChanges, "reopened", "saved"), (STRING)FieldGet(2))
                CheckTableFiles(tablePath, TRUE)
                Check.True(DbCloseArea())
                CheckTableFiles(tablePath, !temporary)
            }, FALSE)
            RETURN

        [Theory, InlineData("stage.record"), InlineData("record"), InlineData("cdx.flush")];
        PUBLIC METHOD TransactionReaderAfterWriteFailure(operation AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR failClose := operation == "stage.record"
                OpenTransactionReader(failClose)
                BEGIN TRANSACTION
                    FieldPut(1, 2)
                    FieldPut(2, "staged")
                    Check.True(DbCommit())
                    USING VAR fault := TransactionFault{operation}
                    IF failClose
                        FieldPut(1, 3)
                        Check.False(DbCloseArea("original"))
                        Check.True(Used("original"))
                    ELSE
                        Check.True(DbCloseArea("original"))
                    ENDIF
                    DbSelectArea("firstreader")
                    SET ORDER TO TAG byid
                    Check.False(DbSeek(3))
                    Check.True(DbSeek(2))
                    Check.Equal("staged", (STRING)FieldGet(2))
                IF failClose
                    ROLLBACK
                ELSE
                    Check.ThrowsAny<IOException>({ => DbTransactionManager.EndTransaction() })
                ENDIF
                Check.Equal(0, TxnLevel())
                Check.Equal("saved", (STRING)FieldGet(2))
                Check.False(DbSeek(2))
                Check.True(DbSeek(1))
            }, FALSE)
            RETURN

        [Theory, InlineData("original"), InlineData("firstreader"), InlineData("")];
        PUBLIC METHOD TemporaryTransactionLastClose(firstAlias AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR tablePath := OpenTransactionReader(TRUE)
                BEGIN TRANSACTION
                    FieldPut(2, "discarded")
                    IF firstAlias == ""
                        Check.True(RuntimeState.Workareas:CloseAll())
                    ELSE
                        Check.True(DbCloseArea(firstAlias))
                        CheckTableFiles(tablePath, TRUE)
                        Check.True(DbCloseArea(IIF(firstAlias == "original", "firstreader", "original")))
                    ENDIF
                    CheckTableFiles(tablePath, FALSE)
                END TRANSACTION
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
                DbSelectArea("otherrows")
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
                Check.False(File.Exists(DBF()))
                Check.False(File.Exists(System.IO.Path.ChangeExtension(DBF(), ".fpt")))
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

        [Theory, InlineData(""), InlineData("DBFVFP"), InlineData("DBFNTX")];
        PUBLIC METHOD InvalidReaderLeavesOriginalOpen(driver AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                IF driver == ""
                    CREATE CURSOR original (id I)
                ELSE
                    Check.True(DbCreate("original.dbf", {{"ID", "N", 8, 0}}, driver, TRUE, "original"))
                ENDIF
                DbAppend()
                FieldPut(1, 11)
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
                IF driver == "DBFNTX"
                    Check.ThrowsAny<Error>({ =>
                        USE (path) AGAIN IN 0 ALIAS reader NOUPDATE
                    })
                ENDIF
                Check.Same(source, RuntimeState.Workareas:CurrentWorkarea)
                Check.Equal(11, (INT)FieldGet(1))
                Check.Equal(1, RuntimeState.Workareas:OpenAliases:Count)
            }, FALSE)
            RETURN
    END CLASS
END NAMESPACE
