USING XSharp.TestSupport
USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.RDD
USING XSharp.RDD.Enums
USING System.Diagnostics
USING System.Threading
USING Xunit
USING XunitAssert := Xunit.Assert

#include "FoxProSql.xh"

BEGIN NAMESPACE XSharp.VFP.Tests


    [Xunit.Trait("Suite", "EmbeddedSQL")];
    [Xunit.Trait("Verification", "Durability")];
    PUBLIC CLASS TransactionObserverTests
        [Fact];
        PUBLIC METHOD CommitWaitsForRelatedTableOpen() AS VOID
            RunInEmbeddedSqlScope({ =>
                VAR folder := TransactionTests.CreateRiPair()
                XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(folder, "ri_parent.dbf"), "ri_parent", TRUE, FALSE))
                BEGIN TRANSACTION
                    DELETE FROM ri_parent WHERE id = "one"
                VAR child := Path.Combine(folder, "ri_child.dbf")
                USING VAR publisher := FileStream{child, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
                publisher:Lock(281474976710656L, 1)
                LOCAL waited := FALSE AS LOGIC
                TransactionFault.Install({op, fileName =>
                    IF op == "publication.wait" .AND. String.Equals(child, fileName, StringComparison.OrdinalIgnoreCase)
                        publisher:Unlock(281474976710656L, 1)
                        waited := TRUE
                    ENDIF
                })
                TRY
                    END TRANSACTION
                    XunitAssert.True(waited)
                    DbGoTo(1)
                    XunitAssert.True(Deleted())
                FINALLY
                    TransactionFault.Install(NULL)
                END TRY
            }, FALSE)
            RETURN

        [Theory, InlineData("record"), InlineData("dbf.flush"), InlineData("cdx.root")];
        PUBLIC METHOD CascadeFailureWithObserver(operation AS STRING) AS VOID
            RunInEmbeddedSqlScope({ =>
                CreateRiChain()
                VAR observer := DataSession{"cascade observer"}
                VAR writer := RuntimeState.SetDataSession(observer)
                TRY
                    FOREACH VAR name IN <STRING>{"rp", "rc", "leaf"}
                        XunitAssert.True(DbUseArea(TRUE, "DBFVFP", Path.Combine(SetDefault(), name + ".dbf"), name, TRUE, TRUE))
                    NEXT
                    RuntimeState.SetDataSession(writer)
                    BEGIN TRANSACTION
                        UPDATE rp SET id = 2 WHERE id = 1
                    CheckChain(observer, 1)
                    LOCAL observed := FALSE AS LOGIC
                    TransactionFault.Install({op, fileName =>
                        IF op == operation
                            VAR previous := RuntimeState.SetDataSession(observer)
                            TRY
                                FOREACH VAR name IN <STRING>{"rp", "rc", "leaf"}
                                    DbSelectArea(name)
                                    XunitAssert.Null(observer:CurrentWorkarea:GetValue(1))
                                    XunitAssert.Equal((DWORD)Gencode.EG_LOCK_ERROR, ((Error)RuntimeState.LastRddError):GenCode)
                                NEXT
                                observed := TRUE
                            FINALLY
                                RuntimeState.SetDataSession(previous)
                            END TRY
                            THROW IOException{"Interrupted cascade on " + fileName}
                        ENDIF
                    })
                    XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.EndTransaction() })
                    TransactionFault.Install(NULL)
                    XunitAssert.True(observed)
                    XunitAssert.Equal(DbTransactionOutcome.RolledBack, DbTransactionManager.LastOutcome)
                    CheckChain(observer, 1)
                    BEGIN TRANSACTION
                        UPDATE rp SET id = 2 WHERE id = 1
                    END TRANSACTION
                    CheckChain(observer, 2)
                    BEGIN TRANSACTION
                        DELETE FROM rp WHERE id = 2
                        CheckChain(observer, 2)
                    ROLLBACK
                    CheckChain(observer, 2)
                FINALLY
                    TransactionFault.Install(NULL)
                    RuntimeState.SetDataSession(observer)
                    observer:CloseAll()
                    RuntimeState.SetDataSession(writer)
                END TRY
            }, FALSE)
            RETURN

        PRIVATE STATIC METHOD CheckChain(observer AS DataSession, expected AS INT) AS VOID
            VAR previous := RuntimeState.SetDataSession(observer)
            TRY
                SELECT p.id, l.notes FROM rp p JOIN rc c ON p.id = c.id JOIN leaf l ON c.id = l.pid INTO CURSOR chain_result
                XunitAssert.Equal(1, (INT)RecCount())
                XunitAssert.Equal(expected, (INT)FieldGet(1))
                XunitAssert.Equal("keep", (STRING)FieldGet(2))
                DbCloseArea()
            FINALLY
                RuntimeState.SetDataSession(previous)
            END TRY
            RETURN

    END CLASS
END NAMESPACE
