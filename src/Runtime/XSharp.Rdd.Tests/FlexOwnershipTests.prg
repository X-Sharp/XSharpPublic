//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.IO
USING Xunit
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING XSharp.TestSupport

BEGIN NAMESPACE XSharp.RDD.Tests
    [Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS FlexOwnershipTests
        [Theory, InlineData(TYPEOF(DBFFPT), 10), InlineData(TYPEOF(DBFCDX), 10), ;
            InlineData(TYPEOF(DBFMEMO), 10), InlineData(TYPEOF(DBFMEMOCDX), 10), ;
            InlineData(TYPEOF(DBFVFP), 4), InlineData(TYPEOF(DBFVFP), 10)];
        PUBLIC METHOD CancelRelocation(driver AS System.Type, width AS INT) AS VOID
            WithRddDirectory({dir =>
                USING VAR table := (DBF)Activator.CreateInstance(driver)
                VAR info := DbOpenInfo{Path.Combine(dir, "pending.dbf"), "pending", 1, FALSE, FALSE}
                table:SetFieldExtent(2)
                table:CreateFields(<RddFieldInfo>{RddFieldInfo{"Notes", "M", width, 0}, RddFieldInfo{"Other", "M", width, 0}})
                Assert.True(table:Create(info))
                Assert.True(table:Append(TRUE))
                Assert.True(table:PutValue(1, "saved"))
                Assert.True(table:PutValue(2, "neighbor"))
                Assert.True(table:Flush())
                VAR original := table:_getMemoBlockNumber(1)
                VAR larger := String{c'x', 2050}
                Assert.True(table:PutValue(1, larger))
                Assert.True(table:PutValue(1, ""))
                Assert.True(table:PutValue(1, "third"))
                BEGIN USING VAR fault := DbfWriteFault{table}
                    Assert.False(table:GoCold())
                    Assert.True(table:IsHot)
                    RuntimeState.LastRddError := NULL
                END USING
                table:Info(DbInfo.DBI_ROLLBACK, NULL)
                Assert.Equal(original, table:_getMemoBlockNumber(1))
                Assert.Equal("saved", (STRING)table:GetValue(1))
                VAR source := Path.Combine(dir, "notes.txt")
                File.WriteAllText(source, larger)
                Assert.True(table:PutValueFile(1, source))
                Assert.True(table:Refresh())
                Assert.Equal("saved", (STRING)table:GetValue(1))
                Assert.True(table:Delete())
                Assert.True(table:GoCold())
                Assert.True(table:Recall())
                Assert.True(table:GoCold())
                Assert.Equal("saved", (STRING)table:GetValue(1))
                Assert.True(table:PutValue(1, ""))
                Assert.True(table:Flush())
                Assert.Equal(0, table:_getMemoBlockNumber(1))
                Assert.Equal("neighbor", (STRING)table:GetValue(2))
                Assert.True(table:Close())
            })
            RETURN
    END CLASS
END NAMESPACE
