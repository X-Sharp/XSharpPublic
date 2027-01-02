//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.IO
USING Xunit
USING XSharp.RDD
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.RDD.Tests
    [Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS FlexIndexTests
        // Check both trees independently of the runtime's page decoder.
        PRIVATE STATIC METHOD AssertDepth(name AS STRING, depth AS INT) AS VOID
            VAR bytes := File.ReadAllBytes(Path.ChangeExtension(name, ".fpt"))
            FOREACH VAR offset IN <INT>{524, 528}
                VAR page := BitConverter.ToInt32(bytes, offset)
                FOR VAR level := 1 TO depth
                    Assert.InRange(page, 1024, bytes:Length - 1018)
                    VAR flags := (INT)BitConverter.ToUInt16(bytes, page + 8)
                    Assert.Equal(IIF(level == depth, 1, 0), flags & 1)
                    IF level < depth
                        Assert.InRange(flags >> 2, 2, 84)
                        page := BitConverter.ToInt32(bytes, page + 18)
                    ENDIF
                NEXT
            NEXT
            RETURN

        [Fact];
        PUBLIC METHOD SplitAndCollapseBothBranchRoots() AS VOID
            // Ascending inserts split each full leaf at 63 entries. 5,400
            // separate holes force more than 84 children under both roots.
            VAR rows := 5400
            VAR previous := RuntimeState.MemoBlockSize
            TRY
                RuntimeState.MemoBlockSize := 64
                WithRddDirectory({dir =>
                    VAR name := Path.Combine(dir, "deep.dbf")
                    USING VAR table := DBFFPT{}
                    table:SetFieldExtent(2)
                    table:CreateFields(<RddFieldInfo>{RddFieldInfo{"Edit", "M", 10, 0}, RddFieldInfo{"Keep", "M", 10, 0}})
                    Assert.True(table:Create(DbOpenInfo{name, "deep", 1, FALSE, FALSE}))
                    FOR VAR i := 1 TO rows
                        Assert.True(table:Append(TRUE))
                        Assert.True(table:PutValue(1, "old"))
                        Assert.True(table:PutValue(2, i:ToString()))
                    NEXT
                    Assert.True(table:GoTop())
                    VAR first := table:_getMemoBlockNumber(1)
                    FOR VAR i := 1 TO rows
                        Assert.True(table:PutValue(1, ""))
                        Assert.True(table:Skip(1))
                    NEXT
                    Assert.True(table:Close())
                    AssertDepth(name, 3)

                    USING VAR writer := DBFFPT{}
                    Assert.True(writer:Open(DbOpenInfo{name, "deep", 1, FALSE, FALSE}))
                    Assert.True(writer:GoTop())
                    FOR VAR i := 1 TO rows
                        Assert.True(writer:PutValue(1, "new"))
                        Assert.Equal(first + (i - 1) * 2, writer:_getMemoBlockNumber(1))
                        Assert.True(writer:Skip(1))
                    NEXT
                    Assert.True(writer:Close())
                    AssertDepth(name, 1)

                    USING VAR reader := DBFFPT{}
                    Assert.True(reader:Open(DbOpenInfo{name, "deep", 1, FALSE, TRUE}))
                    Assert.True(reader:GoTop())
                    FOR VAR i := 1 TO rows
                        Assert.Equal("new", (STRING)reader:GetValue(1))
                        Assert.Equal(i:ToString(), (STRING)reader:GetValue(2))
                        Assert.True(reader:Skip(1))
                    NEXT
                    Assert.True(reader:Close())
                })
            FINALLY
                RuntimeState.MemoBlockSize := previous
            END TRY
            RETURN
    END CLASS
END NAMESPACE
