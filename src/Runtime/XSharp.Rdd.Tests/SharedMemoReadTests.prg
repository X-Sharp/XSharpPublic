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

BEGIN NAMESPACE XSharp.RDD.Tests
    [Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS SharedMemoReadTests
        PRIVATE STATIC METHOD WithNotes(driver AS System.Type, width AS INT, work AS Action<STRING>) AS VOID
            WithRddDirectory({dir =>
                VAR name := Path.Combine(dir, "notes.dbf")
                USING VAR creator := (DBF)Activator.CreateInstance(driver)
                creator:SetFieldExtent(1)
                creator:CreateFields(<RddFieldInfo>{RddFieldInfo{"Notes", "M", width, 0}})
                Assert.True(creator:Create(DbOpenInfo{name, "create", 1, FALSE, FALSE}))
                FOREACH VAR text IN <STRING>{"original", "sentinel"}
                    Assert.True(creator:Append(TRUE))
                    Assert.True(creator:PutValue(1, text))
                NEXT
                Assert.True(creator:Close())

                VAR reuse := RuntimeState.MemoReuse
                VAR readLock := RuntimeState.MemoReadLock
                TRY
                    work(name)
                FINALLY
                    RuntimeState.MemoReadLock := readLock
                    RuntimeState.MemoReuse := reuse
                END TRY
            })
            RETURN

        [Theory, InlineData(TYPEOF(DBFFPT), 10, TRUE), InlineData(TYPEOF(DBFCDX), 10, TRUE), ;
            InlineData(TYPEOF(DBFMEMO), 10, TRUE), InlineData(TYPEOF(DBFMEMOCDX), 10, TRUE), ;
            InlineData(TYPEOF(DBFVFP), 4, TRUE), InlineData(TYPEOF(DBFVFP), 10, TRUE), ;
            InlineData(TYPEOF(DBFVFP), 4, FALSE)];
        PUBLIC METHOD CachedMemoPointer(driver AS System.Type, width AS INT, readerReuse AS LOGIC) AS VOID
            WithNotes(driver, width, {name =>
                USING VAR writer := (DBF)Activator.CreateInstance(driver)
                USING VAR reader := (DBF)Activator.CreateInstance(driver)
                RuntimeState.MemoReadLock := TRUE
                RuntimeState.MemoReuse := TRUE
                Assert.True(writer:Open(DbOpenInfo{name, "writer", 1, TRUE, FALSE}))
                RuntimeState.MemoReuse := readerReuse
                Assert.True(reader:Open(DbOpenInfo{name, "reader", 2, TRUE, TRUE}))
                RuntimeState.MemoReadLock := FALSE
                RuntimeState.MemoReuse := FALSE
                Assert.True(reader:GoTop())
                Assert.Equal("original", (STRING)reader:GetValue(1))
                VAR original := reader:_getMemoBlockNumber(1)
                Assert.True(writer:GoTop())
                VAR recordLock := DbLockInfo{}
                recordLock:@@Method := DbLockInfo.LockMethod.Exclusive
                Assert.True(writer:Lock(REF recordLock))
                VAR replacement := String{c'x', 2050}
                Assert.True(writer:PutValue(1, replacement))
                Assert.Equal("original", (STRING)reader:GetValue(1))
                Assert.Equal(replacement, (STRING)writer:GetValue(1))
                Assert.True(writer:Flush())
                Assert.True(writer:Append(TRUE))
                Assert.True(writer:PutValue(1, "other"))
                Assert.Equal(original, writer:_getMemoBlockNumber(1))
                Assert.True(writer:Flush())

                // The reader has not moved since the original block was retired.
                Assert.Equal(replacement:Length, reader:GetValueLength(1))
                Assert.Equal(replacement, (STRING)reader:GetValue(1))
                Assert.Equal(replacement:Length + 8, (INT)reader:FieldInfo(1, DbFieldInfo.DBS_BLOB_LEN, NULL))
                VAR output := Path.ChangeExtension(name, ".txt")
                Assert.True(reader:GetValueFile(1, output))
                Assert.Equal(replacement, File.ReadAllText(output))
                Assert.True(reader:GoTo(2))
                Assert.Equal("sentinel", (STRING)reader:GetValue(1))
                Assert.True(reader:GoTo(3))
                Assert.Equal("other", (STRING)reader:GetValue(1))
                Assert.True(reader:Close())
                Assert.True(writer:Close())
            })
            RETURN
    END CLASS
END NAMESPACE
