USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.RDD
USING XSharp.RDD.Enums
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE FoxEmbeddedSql.Tests


    PUBLIC CLASS TransactionConcurrencyTests

        [Theory, InlineData(FALSE, FALSE), InlineData(TRUE, FALSE), InlineData(FALSE, TRUE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD RetainedLocksExpireAcrossAliases(commitChanges AS LOGIC, fileLock AS LOGIC) AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR tablePath := Path.Combine(SetDefault(), "owner.dbf")
                CREATE TABLE owner FREE (id I)
                INSERT INTO owner VALUES (1)
                DbCloseArea("owner")
                DbUseArea(TRUE, "DBFVFP", tablePath, "borrower", TRUE, FALSE)
                DbUseArea(TRUE, "DBFVFP", tablePath, "owner", TRUE, FALSE)
                XunitAssert.True(MakeTransactable("owner"))
                VAR session := RuntimeState.DataSession
                VAR observer := DataSession{"lock observer"}
                VAR tries := RuntimeState.LockTries
                TRY
                    RuntimeState.LockTries := 1
                    BEGIN TRANSACTION
                        DbGoTo(1)
                        IF fileLock
                            XunitAssert.True(Flock())
                        ELSE
                            XunitAssert.True(DbRLock())
                        ENDIF
                        FieldPut(1, 2)
                        DbUnlock()
                        IF fileLock
                            XunitAssert.True(Flock())
                            DbUnlock()
                        ENDIF
                        DbSelectArea("borrower")
                        XunitAssert.True(DbRLock(1))
                        RuntimeState.SetDataSession(observer)
                        DbUseArea(TRUE, "DBFVFP", tablePath, "observer", TRUE, FALSE)
                        XunitAssert.False(DbRLock(1))
                        RuntimeState.SetDataSession(session)
                        XunitAssert.True(DbCloseArea("owner"))
                    IF commitChanges
                        END TRANSACTION
                    ELSE
                        ROLLBACK
                    ENDIF
                    DbSelectArea("borrower")
                    XunitAssert.Equal(0, (INT)ALen(DbRLockList()))
                    RuntimeState.SetDataSession(observer)
                    XunitAssert.True(DbRLock(1))
                    DbGoTo(1)
                    XunitAssert.Equal(IIF(commitChanges, 2, 1), (INT)FieldGet(1))
                    RuntimeState.SetDataSession(session)
                    XunitAssert.False(DbRLock(1))
                FINALLY
                    RuntimeState.SetDataSession(observer)
                    observer:CloseAll()
                    RuntimeState.SetDataSession(session)
                    RuntimeState.LockTries := tries
                END TRY
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD FailedExclusiveReopenPreservesSharedOwner() AS VOID
            RunInEmbeddedSqlScope({ =>
                CREATE TABLE protected_rows FREE (id I)
                INSERT INTO protected_rows VALUES (1)
                VAR tablePath := (STRING)DbInfo(DBI_FULLPATH)
                DbCloseArea()
                DbUseArea(TRUE, "DBFVFP", tablePath, "original", TRUE, FALSE)
                XunitAssert.True(MakeTransactable())
                BEGIN TRANSACTION
                    DbGoTo(1)
                    XunitAssert.True(DbRLock())
                    FieldPut(1, 2)
                    XunitAssert.True(DbCloseArea("original"))
                    TRY
                        DbUseArea(TRUE, "DBFVFP", tablePath, "denied", FALSE, FALSE)
                    CATCH ex AS Error
                        XunitAssert.True(ex:SubCode != 0)
                    END TRY
                    XunitAssert.False(Used("denied"))
                    DbUseArea(TRUE, "DBFVFP", tablePath, "reader", TRUE, TRUE)
                    DbGoTo(1)
                    XunitAssert.Equal(2, (INT)FieldGet(1))
                END TRANSACTION
                DbCloseArea("reader")
                DbUseArea(TRUE, "DBFVFP", tablePath, "checkrow", FALSE, FALSE)
                DbGoTo(1)
                XunitAssert.Equal(2, (INT)FieldGet(1))
            }, FALSE)
            RETURN
    END CLASS

END NAMESPACE
