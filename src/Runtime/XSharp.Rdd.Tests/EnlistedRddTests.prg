//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.IO
USING System.Threading
USING System.Transactions
USING XSharp.RDD
USING XSharp.RDD.Support
USING Xunit

BEGIN NAMESPACE XSharp.RDD.Tests
    [Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS EnlistedRddTests
        PRIVATE STATIC METHOD WithTable(work AS Action<DBFVFP>) AS VOID
            WithRddDirectory({dir =>
                VAR session := DataSession{"enlisted DBFVFP"}
                VAR previous := RuntimeState.SetDataSession(session)
                VAR table := DBFVFP{}
                TRY
                    table:SetFieldExtent(2)
                    table:CreateFields(<RddFieldInfo>{RddFieldInfo{"Id", "I", 4, 0}, RddFieldInfo{"Note", "M", 4, 0}})
                    Assert.True(table:Create(DbOpenInfo{Path.Combine(dir, "enrolled.dbf"), "enrolled", 1, FALSE, FALSE}))
                    Assert.True(session:SetArea(1, table))
                    Assert.True(table:Append(TRUE))
                    Assert.True(table:PutValue(1, 1))
                    Assert.True(table:PutValue(2, "original"))
                    Assert.True(table:Flush())
                    Assert.True(DbTransactionManager.MakeRddTransactable(table))
                    work(table)
                FINALLY
                    DataSession.Close(session)
                    RuntimeState.SetDataSession(previous)
                END TRY
            })
            RETURN

        PRIVATE STATIC METHOD Enlist(timeoutSeconds := 30 AS INT) AS TransactionScope
            VAR options := TransactionOptions{} { IsolationLevel := IsolationLevel.ReadCommitted, Timeout := TimeSpan.FromSeconds(timeoutSeconds) }
            VAR scope := TransactionScope{TransactionScopeOption.Required, options}
            DbTransactionManager.EnlistTransaction(Transaction.Current)
            RETURN scope

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DirectWritesAndConflictingAmbientScopes(commit AS LOGIC) AS VOID
            WithTable({table =>
                BEGIN USING VAR root := Enlist()
                    Assert.True(table:PutValue(1, 2))
                    Assert.True(table:PutValue(2, "changed"))
                    BEGIN USING VAR suppressed := TransactionScope{TransactionScopeOption.Suppress}
                        Assert.False(table:PutValue(1, 3))
                        Assert.Equal(1593u, ((Error)RuntimeState.LastRddError):SubCode)
                        Assert.Null(table:GetValue(2))
                        Assert.False(table:Append(TRUE))
                        Assert.False(table:GoTop())
                        Assert.False(table:Delete())
                        Assert.False(table:Recall())
                        Assert.False(table:Flush())
                        Assert.False(RuntimeState.DataSession:CloseArea(1))
                        Assert.False(RuntimeState.DataSession:CloseAll())
                        Assert.Same(table, RuntimeState.DataSession:GetRDD(1))
                    END USING
                    Assert.Equal(2, (INT)table:GetValue(1))
                    Assert.True(table:Flush())
                    IF commit
                        root:Complete()
                    ENDIF
                END USING
                Assert.False(DbTransactionManager.IsEnlisted)
                Assert.True(table:GoTop())
                Assert.Equal(1u, table:RecCount)
                Assert.Equal(IIF(commit, 2, 1), (INT)table:GetValue(1))
                Assert.Equal(IIF(commit, "changed", "original"), (STRING)table:GetValue(2))
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD TimeoutDiscardsPendingRecordsWithoutRacingTheCaller(busy AS LOGIC) AS VOID
            WithTable({table =>
                BEGIN USING VAR root := Enlist(1)
                    VAR ambient := Transaction.Current
                    Assert.True(table:PutValue(1, 12))
                    Assert.True(table:PutValue(2, "discard"))
                    IF busy
                        BEGIN USING VAR lease := table:BeginOrderRead()
                            Assert.NotNull(lease)
                            Assert.True(SpinWait.SpinUntil({ => ambient:TransactionInformation:Status == TransactionStatus.Aborted }, 10000))
                            Assert.True(DbTransactionManager.IsEnlisted)
                            Assert.Equal(1, DbTransactionManager.CurrentLevel)
                        END USING
                    ENDIF
                    Assert.True(SpinWait.SpinUntil({ => !DbTransactionManager.IsEnlisted }, 10000))
                    Assert.Equal(TransactionStatus.Aborted, ambient:TransactionInformation:Status)
                    Assert.Equal(DbTransactionOutcome.RolledBack, DbTransactionManager.LastOutcome)
                    Assert.Null(DbTransactionManager.LastEnlistmentError)
                    BEGIN USING VAR hidden := TransactionScope{TransactionScopeOption.Suppress}
                        Assert.True(table:GoTop())
                    END USING
                    Assert.False(table:PutValue(1, 99))
                    Assert.Equal(1593u, ((Error)RuntimeState.LastRddError):SubCode)
                END USING
                Assert.True(table:GoTop())
                Assert.Equal(1, (INT)table:GetValue(1))
                Assert.Equal("original", (STRING)table:GetValue(2))
                Assert.True(table:PutValue(1, 3))
                Assert.True(table:Flush())
            })
            RETURN
    END CLASS
END NAMESPACE
