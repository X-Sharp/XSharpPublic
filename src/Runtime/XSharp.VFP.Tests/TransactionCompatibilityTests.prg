USING XSharp.TestSupport
USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.RDD
USING XSharp.RDD.Enums
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests


    [Xunit.Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS TransactionCompatibilityTests

        [Theory, InlineData("DBF"), InlineData("DBFNTX"), InlineData("DBFCDX"), InlineData("DBFVFP")];
        PUBLIC METHOD UnenrolledWritesAndIndexesSurviveRollback(driver AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE CURSOR staged (id I)
                XunitAssert.True(MakeTransactable("staged"))
                VAR tablePath := Path.Combine(SetDefault(), "regular.dbf")
                VAR indexPath := Path.ChangeExtension(tablePath, IIF(driver == "DBFNTX", ".ntx", ".cdx"))
                VAR indexed := driver != "DBF"
                XunitAssert.True(DbCreate(tablePath, {{"ID", "N", 8, 0}}, driver, TRUE, "regular"))
                XunitAssert.False(IsTransactable("regular"))
                IF indexed
                    XunitAssert.True(DbCreateIndex(indexPath, "ID", {|| FieldGet(1)}, FALSE))
                ENDIF
                BEGIN TRANSACTION
                    INSERT INTO staged VALUES (1)
                    DbSelectArea("regular")
                    FOR VAR row := 1 TO 200
                        DbAppend()
                        FieldPut(1, row)
                    NEXT
                    DbCommit()
                    DbGoTo(1)
                    FieldPut(1, 501)
                    DbCommit()
                    IF indexed
                        XunitAssert.True(OrdListRebuild())
                        XunitAssert.True(DbSeek(501))
                        XunitAssert.False(DbSeek(1))
                    ENDIF
                ROLLBACK
                XunitAssert.Equal(0, (INT)RecCount("staged"))
                XunitAssert.True(DbCloseArea("regular"))
                DbUseArea(TRUE, driver, tablePath, "regular", TRUE, FALSE)
                XunitAssert.Equal(200, (INT)RecCount())
                IF indexed
                    IF OrdCount() == 0
                        XunitAssert.True(OrdListAdd(indexPath))
                    ENDIF
                    OrdSetFocus(1)
                    XunitAssert.True(DbSeek(501))
                    XunitAssert.Equal(1, (INT)RecNo())
                    XunitAssert.True(DbSeek(200))
                ENDIF
                DbGoTo(1)
                XunitAssert.True(DbRLock())
                XunitAssert.Equal(501, (INT)FieldGet(1))
                DbUnlock()
                XunitAssert.True(Flock())
                DbUnlock()
            }, FALSE)
            RETURN
    END CLASS

END NAMESPACE
