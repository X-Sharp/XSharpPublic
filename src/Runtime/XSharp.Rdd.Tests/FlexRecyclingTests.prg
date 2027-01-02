//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

#pragma options ("az", ON)

USING System
USING System.IO
USING Xunit
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.RDD.Tests
    [Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS FlexRecyclingTests
        PRIVATE STATIC METHOD WithMemo(driver AS System.Type, size AS INT, work AS Action<DBF, DbOpenInfo, STRING>, reuse := TRUE AS LOGIC) AS VOID
            WithRddDirectory({dir =>
                VAR previous := RuntimeState.MemoBlockSize
                VAR oldReuse := RuntimeState.MemoReuse
                VAR oldLock := RuntimeState.MemoReadLock
                TRY
                    RuntimeState.MemoBlockSize := (WORD)size
                    RuntimeState.MemoReuse := reuse
                    RuntimeState.MemoReadLock := FALSE
                    USING VAR table := (DBF)Activator.CreateInstance(driver)
                    VAR info := DbOpenInfo{Path.Combine(dir, "notes.dbf"), "notes", 1, FALSE, FALSE}
                    VAR width := IIF(driver == TYPEOF(DBFVFP), 4, 10)
                    table:SetFieldExtent(1)
                    table:CreateFields(<RddFieldInfo>{RddFieldInfo{"Notes", "M", width, 0}})
                    Assert.True(table:Create(info))
                    TRY
                        work(table, info, ((FileStream)table:Info(DbInfo.DBI_MEMOSTREAM, NULL)):Name)
                    FINALLY
                        table:Close()
                    END TRY
                FINALLY
                    RuntimeState.MemoBlockSize := previous
                    RuntimeState.MemoReuse := oldReuse
                    RuntimeState.MemoReadLock := oldLock
                END TRY
            })
            RETURN

        PRIVATE STATIC METHOD AppendMemo(table AS DBF, text AS STRING) AS INT
            Assert.True(table:Append(TRUE))
            Assert.True(table:PutValue(1, text))
            Assert.True(table:GoCold())
            VAR block := table:_getMemoBlockNumber(1)
            Assert.True(block > 0)
            RETURN block

        PRIVATE STATIC METHOD ClearMemo(table AS DBF, row AS INT) AS VOID
            Assert.True(table:GoTo((DWORD)row))
            Assert.True(table:PutValue(1, ""))
            Assert.True(table:GoCold())
            Assert.Equal(0, table:_getMemoBlockNumber(1))
            RETURN

        PRIVATE STATIC METHOD CheckMemo(table AS DBF, row AS INT, text AS STRING) AS VOID
            Assert.True(table:GoTo((DWORD)row))
            Assert.Equal(text:Length, table:GetValueLength(1))
            Assert.Equal(text, (STRING)table:GetValue(1))
            RETURN

        // Tokens are big-endian. The Flex header, page metadata and keys are little-endian.
        PRIVATE STATIC METHOD CheckToken(bytes AS BYTE[], pos AS INT, kind AS INT, length AS INT) AS VOID
            Assert.Equal(kind, System.Net.IPAddress.NetworkToHostOrder(BitConverter.ToInt32(bytes, pos)))
            Assert.Equal(length, System.Net.IPAddress.NetworkToHostOrder(BitConverter.ToInt32(bytes, pos + 4)))
            RETURN

        PRIVATE STATIC METHOD CheckLeaf(bytes AS BYTE[], header AS INT, keys AS INT[]) AS VOID
            VAR pos := BitConverter.ToInt32(bytes, header)
            Assert.True(pos >= 1024)
            CheckToken(bytes, pos, 1000, 1010)
            VAR flags := (INT)BitConverter.ToUInt16(bytes, pos + 8)
            Assert.Equal(1, flags % 2)
            Assert.Equal(keys:Length, (flags >> 2) * 2)
            FOR VAR i := 0 TO keys:Length - 1
                Assert.Equal(keys[i], BitConverter.ToInt32(bytes, pos + 10 + i * 4))
            NEXT
            RETURN

        [Theory, InlineData(TYPEOF(DBFFPT)), InlineData(TYPEOF(DBFCDX)), InlineData(TYPEOF(DBFVFP)), ;
            InlineData(TYPEOF(DBFMEMO)), InlineData(TYPEOF(DBFMEMOCDX))];
        PUBLIC METHOD BestFitAndSplit(driver AS System.Type) AS VOID
            WithMemo(driver, 64, {table, info, path =>
                VAR large := AppendMemo(table, String{c'a', 504}) * 64
                AppendMemo(table, "one")
                VAR first := AppendMemo(table, String{c'b', 248}) * 64
                AppendMemo(table, "two")
                VAR second := AppendMemo(table, String{c'c', 248}) * 64
                AppendMemo(table, "three")
                ClearMemo(table, 5)
                ClearMemo(table, 1)
                ClearMemo(table, 3)
                Assert.True(table:Close())
                VAR bytes := File.ReadAllBytes(path)
                Assert.Equal(0, (INT)bytes[523])
                CheckLeaf(bytes, 524, <INT>{256, first, 256, second, 512, large})
                CheckLeaf(bytes, 528, <INT>{large, 512, first, 256, second, 256})
                Assert.True(table:Open(info))
                // Best fit breaks ties by offset. Reuse its one-block remainder separately.
                Assert.Equal(first, AppendMemo(table, String{c'd', 184}) * 64)
                Assert.Equal(first + 192, AppendMemo(table, "leftover") * 64)
                Assert.Equal(second, AppendMemo(table, String{c'e', 248}) * 64)
                Assert.Equal(large, AppendMemo(table, String{c'f', 504}) * 64)
                Assert.True(table:Close())
                Assert.Equal((INT64)bytes:Length, FileInfo{path}:Length)
                Assert.True(table:Open(info))
                CheckMemo(table, 2, "one")
                CheckMemo(table, 4, "two")
                CheckMemo(table, 6, "three")
                CheckMemo(table, 7, String{c'd', 184})
                CheckMemo(table, 8, "leftover")
                CheckMemo(table, 9, String{c'e', 248})
                CheckMemo(table, 10, String{c'f', 504})
            })
            RETURN

        [Theory, InlineData(1), InlineData(16), InlineData(64), InlineData(100), InlineData(512)];
        PUBLIC METHOD MergeBothNeighbors(size AS INT) AS VOID
            WithMemo(TYPEOF(DBFVFP), size, {table, info, path =>
                VAR span := size * 16
                VAR part := String{c'x', span - 8}
                VAR start := AppendMemo(table, part)
                AppendMemo(table, part)
                AppendMemo(table, part)
                AppendMemo(table, "guard")
                ClearMemo(table, 3)
                ClearMemo(table, 1)
                ClearMemo(table, 2)
                Assert.True(table:Close())
                VAR bytes := File.ReadAllBytes(path)
                CheckToken(bytes, start * size, 1001, span * 3 - 8)
                CheckLeaf(bytes, 524, <INT>{span * 3, start * size})
                CheckLeaf(bytes, 528, <INT>{start * size, span * 3})
                Assert.True(table:Open(info))
                VAR combined := String{c'y', span * 3 - 8}
                Assert.Equal(start, AppendMemo(table, combined))
                CheckMemo(table, 4, "guard")
                CheckMemo(table, 5, combined)
                ClearMemo(table, 5)
                Assert.True(table:Zap())
                Assert.Equal(start, AppendMemo(table, "after zap"))
                Assert.True(table:Close())
                Assert.True(table:Open(info))
                CheckMemo(table, 1, "after zap")
            })
            RETURN

        PRIVATE STATIC METHOD OpenForUpdate(table AS DBF, info AS DbOpenInfo, shared AS LOGIC) AS VOID
            Assert.True(table:Open(DbOpenInfo{info:FullName, info:Alias, 1, shared, FALSE}))
            IF shared
                // A temporary file lock must not change the recycling policy.
                VAR fileLock := DbLockInfo{}
                fileLock:@@Method := DbLockInfo.LockMethod.File
                Assert.True(table:Lock(REF fileLock))
            ENDIF
            RETURN

        [Theory, InlineData(FALSE, FALSE, FALSE), InlineData(FALSE, FALSE, TRUE), ;
            InlineData(FALSE, TRUE, FALSE), InlineData(FALSE, TRUE, TRUE), ;
            InlineData(TRUE, FALSE, FALSE), InlineData(TRUE, FALSE, TRUE), ;
            InlineData(TRUE, TRUE, FALSE), InlineData(TRUE, TRUE, TRUE)];
        PUBLIC METHOD MemoPolicyAtOpen(shared AS LOGIC, reuse AS LOGIC, readLock AS LOGIC) AS VOID
            WithMemo(TYPEOF(DBFFPT), 64, {table, info, path =>
                VAR first := AppendMemo(table, "free")
                AppendMemo(table, "keep")
                VAR second := AppendMemo(table, String{c'b', 120})
                AppendMemo(table, "guard")
                ClearMemo(table, 1)
                Assert.True(table:Close())
                VAR original := File.ReadAllBytes(path)
                RuntimeState.MemoReuse := reuse
                RuntimeState.MemoReadLock := readLock
                OpenForUpdate(table, info, shared)
                RuntimeState.MemoReuse := !reuse
                RuntimeState.MemoReadLock := !readLock
                VAR canReuse := reuse .AND. (!shared .OR. readLock)
                Assert.Equal(canReuse, AppendMemo(table, "new") == first)
                ClearMemo(table, 3)
                VAR tail := AppendMemo(table, String{c'x', 248})
                ClearMemo(table, 6)
                Assert.True(table:Close())
                VAR bytes := File.ReadAllBytes(path)
                Assert.Equal(tail * 64 + IIF(canReuse, 0, 256), bytes:Length)
                Assert.Equal(0, (INT)bytes[523])
                IF !reuse
                    FOREACH VAR header IN <INT>{524, 528}
                        VAR root := BitConverter.ToInt32(original, header)
                        Assert.Equal(root, BitConverter.ToInt32(bytes, header))
                        Assert.Equal(ArraySegment<BYTE>{original, root, 1018}, ArraySegment<BYTE>{bytes, root, 1018})
                    NEXT
                ENDIF
                RuntimeState.MemoReuse := TRUE
                RuntimeState.MemoReadLock := FALSE
                Assert.True(table:Open(info))
                IF !canReuse
                    Assert.Equal(first, AppendMemo(table, "original hole"))
                ENDIF
                Assert.Equal(reuse, AppendMemo(table, String{c'y', 120}) == second)
                IF shared .AND. reuse .AND. !readLock
                    Assert.Equal(tail, AppendMemo(table, String{c'z', 248}))
                ENDIF
                CheckMemo(table, 2, "keep")
                CheckMemo(table, 4, "guard")
                CheckMemo(table, 5, "new")
            })
            RETURN

        [Theory, InlineData(TYPEOF(DBFFPT)), InlineData(TYPEOF(DBFMEMO)), InlineData(TYPEOF(DBFVFP))];
        PUBLIC METHOD SharedShrinkAndMerge(driver AS System.Type) AS VOID
            WithMemo(driver, 64, {table, info, path =>
                VAR start := AppendMemo(table, String{c'a', 120})
                AppendMemo(table, "last")
                Assert.True(table:Close())
                OpenForUpdate(table, info, TRUE)
                Assert.True(table:GoTop())
                Assert.True(table:PutValue(1, "short"))
                Assert.True(table:GoCold())
                Assert.Equal(start, table:_getMemoBlockNumber(1))
                ClearMemo(table, 2)
                VAR replacement := String{c'z', 120}
                Assert.True(AppendMemo(table, replacement) > start + 2)
                Assert.True(table:Close())
                Assert.True(table:Open(info))
                Assert.Equal(start + 1, AppendMemo(table, replacement))
                CheckMemo(table, 1, "short")
                CheckMemo(table, 3, replacement)
            })
            RETURN

        [Theory, InlineData(TYPEOF(DBFFPT)), InlineData(TYPEOF(DBFMEMO)), InlineData(TYPEOF(DBFVFP))];
        PUBLIC METHOD CachedPointerToFreeRange(driver AS System.Type) AS VOID
            WithMemo(driver, 64, {table, info, path =>
                VAR first := AppendMemo(table, "one")
                AppendMemo(table, "two")
                Assert.True(table:Close())
                USING VAR reader := (DBF)Activator.CreateInstance(driver)
                Assert.True(reader:Open(DbOpenInfo{info:FullName, "reader", 2, TRUE, TRUE}))
                TRY
                    Assert.True(reader:GoTop())
                    Assert.Equal(first, reader:_getMemoBlockNumber(1))
                    OpenForUpdate(table, info, TRUE)
                    ClearMemo(table, 1)
                    ClearMemo(table, 2)
                    Assert.True(table:Flush())

                    // A reader may still have the pointer to what is now a merged free range.
                    Assert.Equal(0, reader:GetValueLength(1))
                    Assert.Equal("", (STRING)reader:GetValue(1))
                    VAR output := System.IO.Path.ChangeExtension(path, "txt")
                    Assert.False(reader:GetValueFile(1, output))
                    Assert.False(File.Exists(output))
                FINALLY
                    reader:Close()
                END TRY
            })
            RETURN

        [Fact];
        PUBLIC METHOD IndependentMemoReopen() AS VOID
            WithMemo(TYPEOF(DBFFPT), 64, {table, info, path =>
                RuntimeState.MemoReuse := TRUE
                AppendMemo(table, "one")
                VAR second := AppendMemo(table, "two")
                AppendMemo(table, "guard")
                ClearMemo(table, 1)
                Assert.True(table:CloseMemFile())
                // Tracking was disabled at creation. Reopening only the memo picks up both settings.
                Assert.Equal(0, BitConverter.ToInt32(File.ReadAllBytes(path), 524))
                Assert.True(table:OpenMemFile(DbOpenInfo{info:FullName, info:Alias, 1, TRUE, FALSE}))
                ClearMemo(table, 2)
                Assert.True(AppendMemo(table, "shared") > second)
                Assert.True(table:CloseMemFile())
                Assert.True(table:OpenMemFile(info))
                Assert.Equal(second, AppendMemo(table, "exclusive"))
                CheckMemo(table, 3, "guard")
            }, FALSE)
            RETURN

        [Fact];
        PUBLIC METHOD LargeTailAndRecall() AS VOID
            WithMemo(TYPEOF(DBFMEMO), 100, {table, info, path =>
                AppendMemo(table, "first")
                VAR text := String{c'x', 70000}
                VAR tail := AppendMemo(table, text)
                Assert.True(table:Delete())
                Assert.True(table:GoCold())
                Assert.True(table:Recall())
                CheckMemo(table, 2, text)
                ClearMemo(table, 2)
                Assert.True(table:Close())
                Assert.Equal((INT64)tail * 100, FileInfo{path}:Length)
                Assert.True(table:Open(info))
                Assert.Equal(tail, AppendMemo(table, text))
                CheckMemo(table, 1, "first")
                CheckMemo(table, 2, "")
                CheckMemo(table, 3, text)
            })
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CrossLeafBoundary(shared AS LOGIC) AS VOID
            WithMemo(TYPEOF(DBFCDX), 64, {table, info, path =>
                VAR blocks := INT[]{127}
                Assert.True(table:Close())
                OpenForUpdate(table, info, shared)
                FOR VAR i := 0 TO blocks:Length - 1
                    blocks[i] := AppendMemo(table, "free")
                    AppendMemo(table, "keep-" + i:ToString())
                NEXT
                FOR VAR i := blocks:Length - 1 DOWNTO 1
                    ClearMemo(table, i * 2 + 1)
                NEXT
                Assert.True(table:Close())
                VAR bytes := File.ReadAllBytes(path)
                FOREACH VAR header IN <INT>{524, 528}
                    VAR root := BitConverter.ToInt32(bytes, header)
                    Assert.Equal(126, (INT)BitConverter.ToUInt16(bytes, root + 8) >> 2)
                NEXT
                OpenForUpdate(table, info, shared)
                ClearMemo(table, 1)
                Assert.True(table:Close())
                bytes := File.ReadAllBytes(path)
                FOREACH VAR header IN <INT>{524, 528}
                    VAR root := BitConverter.ToInt32(bytes, header)
                    CheckToken(bytes, root, 1000, 1010)
                    Assert.Equal(0, (INT)BitConverter.ToUInt16(bytes, root + 8) % 2)
                NEXT
                Assert.True(table:Open(info))
                FOR VAR i := 0 TO blocks:Length - 1
                    Assert.Equal(blocks[i], AppendMemo(table, "new-" + i:ToString()))
                NEXT
                Assert.True(table:Close())
                Assert.True(FileInfo{path}:Length <= bytes:Length)
                Assert.True(table:Open(info))
                FOR VAR i := 0 TO blocks:Length - 1
                    CheckMemo(table, i * 2 + 2, "keep-" + i:ToString())
                    CheckMemo(table, blocks:Length * 2 + i + 1, "new-" + i:ToString())
                NEXT
            })
            RETURN

        [Fact];
        PUBLIC METHOD NativeFpt() AS VOID
            WithMemo(TYPEOF(DBFVFP), 64, {table, info, path =>
                Assert.True(table:Close())
                // A native FPT uses byte 512 for its first data token.
                VAR bytes := BYTE[]{512}
                bytes[3] := 8
                bytes[7] := 64
                File.WriteAllBytes(path, bytes)
                Assert.True(table:Open(info))
                VAR text := String{c'x', 1024}
                Assert.Equal(8, AppendMemo(table, text))
                VAR hole := AppendMemo(table, "remove")
                AppendMemo(table, "keep")
                Assert.True(table:Close())
                Assert.True(table:Open(info))
                ClearMemo(table, 2)
                Assert.True(AppendMemo(table, "new") > hole)
                Assert.True(table:Close())
                CheckToken(File.ReadAllBytes(path), 512, 1, text:Length)
                Assert.True(table:Open(info))
                CheckMemo(table, 1, text)
                CheckMemo(table, 3, "keep")
                CheckMemo(table, 4, "new")
            })
            RETURN

        [Theory, InlineData("defect"), InlineData("count"), InlineData("cycle"), InlineData("mismatch"), InlineData("live")];
        PUBLIC METHOD UnsafeIndex(damage AS STRING) AS VOID
            WithMemo(TYPEOF(DBFFPT), 64, {table, info, path =>
                AppendMemo(table, "free")
                VAR live := AppendMemo(table, "keep") * 64
                ClearMemo(table, 1)
                Assert.True(table:Close())
                VAR bytes := File.ReadAllBytes(path)
                VAR lengths := BitConverter.ToInt32(bytes, 524)
                VAR locations := BitConverter.ToInt32(bytes, 528)
                SWITCH damage
                CASE "defect"
                    bytes[523] := 1
                CASE "count"
                    bytes[lengths + 9] := 255
                CASE "cycle"
                    bytes[lengths + 8] := 4
                    Array.Copy(BitConverter.GetBytes(lengths), 0, bytes, lengths + 18, 4)
                OTHERWISE
                    Array.Copy(BitConverter.GetBytes(live), 0, bytes, locations + 10, 4)
                    IF damage == "live"
                        // Both trees agree, but this location holds a live memo.
                        Array.Copy(BitConverter.GetBytes(live), 0, bytes, lengths + 14, 4)
                    ENDIF
                END SWITCH
                File.WriteAllBytes(path, bytes)
                Assert.True(table:Open(info))
                Assert.True(AppendMemo(table, "new") * 64 >= bytes:Length)
                Assert.True(table:Close())
                Assert.True(table:Open(info))
                CheckMemo(table, 2, "keep")
                CheckMemo(table, 3, "new")
            })
            RETURN

        [Theory, InlineData(TYPEOF(DBFFPT)), InlineData(TYPEOF(DBFMEMO)), InlineData(TYPEOF(DBFVFP))];
        PUBLIC METHOD RestoreRawPointer(driver AS System.Type) AS VOID
            WithMemo(driver, 64, {table, info, path =>
                VAR first := AppendMemo(table, "saved")
                VAR original := table:GetRec()
                Assert.True(table:PutValue(1, String{c'b', 512}))
                Assert.True(table:PutRec(original))
                Assert.True(table:GoCold())
                Assert.NotEqual(first, AppendMemo(table, "other"))
                CheckMemo(table, 1, "saved")
                Assert.True(table:PutValue(1, String{c'c', 512}))
                Assert.True(table:CloseMemFile())
                Assert.True(table:OpenMemFile(info))
                Assert.Equal(first, AppendMemo(table, "reused"))
                CheckMemo(table, 1, String{c'c', 512})
            })
            RETURN

        [Theory, InlineData(2, FALSE), InlineData(0, FALSE), InlineData(2, TRUE), InlineData(0, TRUE)];
        PUBLIC METHOD SharedSortedMemoCopy(limit AS INT, readLock AS LOGIC) AS VOID
            WithMemo(TYPEOF(DBFFPT), 64, {table, info, path =>
                AppendMemo(table, "first")
                AppendMemo(table, "second")
                Assert.True(table:Close())
                RuntimeState.MemoReadLock := readLock
                Assert.True(table:Open(DbOpenInfo{info:FullName, "source", 1, TRUE, TRUE}))
                USING VAR target := DBFFPT{}
                target:SetFieldExtent(1)
                target:CreateFields(<RddFieldInfo>{RddFieldInfo{"Notes", "M", 10, 0}})
                Assert.True(target:Create(DbOpenInfo{System.IO.Path.ChangeExtension(path, "copy.dbf"), "copy", 2, FALSE, FALSE}))
                TRY
                    // A limited scan leaves the work area on its last input row.
                    VAR sort := DbSortInfo{1, 1}
                    sort:TransInfo:Source := table
                    sort:TransInfo:Destination := target
                    sort:TransInfo:Items[0] := DbTransItem{}{Source := 1, Destination := 1}
                    sort:TransInfo:Scope:NextCount := (DWORD)limit
                    sort:Items[0] := DbSortItem{}{FieldNo := 1}
                    Assert.True(table:GoTop())
                    Assert.True(table:Sort(sort))
                    Assert.True(target:GoCold())
                    CheckMemo(target, 1, "first")
                    CheckMemo(target, 2, "second")
                FINALLY
                    target:Close()
                END TRY
            })
            RETURN

        [Fact];
        PUBLIC METHOD SmallRemainder() AS VOID
            WithMemo(TYPEOF(DBFFPT), 1, {table, info, path =>
                VAR first := AppendMemo(table, "abcd")
                AppendMemo(table, "keep")
                ClearMemo(table, 1)
                // A three-byte tail cannot hold the next free-space token.
                Assert.NotEqual(first, AppendMemo(table, "a"))
                Assert.Equal(first, AppendMemo(table, "same"))
                CheckMemo(table, 2, "keep")
                CheckMemo(table, 3, "a")
            })
            RETURN

        [Fact];
        PUBLIC METHOD ReservedBlocks() AS VOID
            WithMemo(TYPEOF(DBFFPT), 64, {table, info, path =>
                VAR first := AppendMemo(table, "free")
                AppendMemo(table, "keep")
                ClearMemo(table, 1)
                Assert.True(table:Close())
                VAR bytes := File.ReadAllBytes(path)
                Assert.True(table:Open(info))
                FOREACH VAR address IN <INT>{first, BitConverter.ToInt32(bytes, 524) / 64, BitConverter.ToInt32(bytes, 528) / 64}
                    VAR data := BlobData{}{Data := "invalid", Pointer := address}
                    Assert.Throws<RddError>({ => table:Info(DbInfo.BLOB_DIRECT_PUT, data) })
                    RuntimeState.LastRddError := NULL
                NEXT
                Assert.Equal(first, AppendMemo(table, "safe"))
                CheckMemo(table, 2, "keep")
            })
            RETURN

        [Fact];
        PUBLIC METHOD InterruptedSplit() AS VOID
            WithMemo(TYPEOF(DBFFPT), 64, {table, info, path =>
                VAR first := AppendMemo(table, String{c'x', 248})
                AppendMemo(table, "keep")
                ClearMemo(table, 1)
                Assert.True(table:Close())
                RuntimeState.MemoReadLock := TRUE
                VAR endBefore := FileInfo{path}:Length
                Assert.True(table:Open(DbOpenInfo{info:FullName, "writer", 1, TRUE, FALSE}))
                Assert.True(table:Append(TRUE))
                // Fail only the remainder token after the defect flag is set.
                BEGIN USING VAR blocker := FileStream{path, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
                    VAR offset := (INT64)(first + 1) * 64
                    blocker:Lock(offset, 8)
                    TRY
                        Assert.Throws<RddError>({ => table:PutValue(1, "split") })
                    FINALLY
                        blocker:Unlock(offset, 8)
                    END TRY
                END USING
                RuntimeState.LastRddError := NULL
                Assert.True(table:PutValue(1, "retry"))
                Assert.True(table:_getMemoBlockNumber(1) * 64 >= endBefore)
                Assert.True(table:Close())
                Assert.Equal(1, (INT)File.ReadAllBytes(path)[523])
                Assert.True(table:Open(info))
                Assert.True(AppendMemo(table, "later") * 64 > endBefore)
                CheckMemo(table, 2, "keep")
                CheckMemo(table, 3, "retry")
            })
            RETURN

        [Theory, InlineData(FALSE, FALSE), InlineData(TRUE, FALSE), InlineData(TRUE, TRUE)];
        PUBLIC METHOD DirectAndRootBlocks(shared AS LOGIC, readLock AS LOGIC) AS VOID
            WithRddDirectory({dir =>
                USING VAR table := DBFBLOB{}
                VAR info := DbOpenInfo{Path.Combine(dir, "direct.dbv"), "direct", 1, FALSE, FALSE}
                Assert.True(table:Create(info))
                VAR previous := RuntimeState.MemoReadLock
                TRY
                    IF shared
                        Assert.True(table:Close())
                        RuntimeState.MemoReadLock := readLock
                        Assert.True(table:Open(DbOpenInfo{info:FullName, info:Alias, 1, TRUE, FALSE}))
                    ENDIF
                    VAR data := BlobData{}{Data := TRUE, Length := Int32.MaxValue}
                    VAR first := Convert.ToInt32(table:Info(DbInfo.BLOB_DIRECT_PUT, data))
                    VAR root := BlobData{}{Data := "root", Length := Int32.MaxValue}
                    Assert.True((LOGIC)table:Info(DbInfo.BLOB_ROOT_PUT, root))
                    data:Pointer := first
                    data:Data := String{c'a', 512}
                    data:Pointer := Convert.ToInt32(table:Info(DbInfo.BLOB_DIRECT_PUT, data))
                    Assert.NotEqual(first, data:Pointer)
                    VAR small := BlobData{}{Data := FALSE, Length := Int32.MaxValue}
                    small:Pointer := Convert.ToInt32(table:Info(DbInfo.BLOB_DIRECT_PUT, small))
                    Assert.Equal(!shared .OR. readLock, small:Pointer == first)
                    IF shared .AND. !readLock
                        VAR stale := BlobData{}{Pointer := first, Length := Int32.MaxValue}
                        Assert.Null(table:Info(DbInfo.BLOB_DIRECT_GET, stale))
                    ENDIF
                    root:Data := String{c'b', 4096}
                    Assert.True((LOGIC)table:Info(DbInfo.BLOB_ROOT_PUT, root))
                    VAR reused := BlobData{}{Data := "next", Length := Int32.MaxValue}
                    reused:Pointer := Convert.ToInt32(table:Info(DbInfo.BLOB_DIRECT_PUT, reused))
                    Assert.Equal(!shared .OR. readLock, reused:Pointer == first + 8)
                    Assert.True(table:Close())
                    Assert.True(table:Open(info))
                    Assert.Equal(root:Data, table:Info(DbInfo.BLOB_ROOT_GET, root))
                    FOREACH VAR item IN <BlobData>{data, small, reused}
                        Assert.Equal(item:Data, table:Info(DbInfo.BLOB_DIRECT_GET, item))
                    NEXT
                FINALLY
                    RuntimeState.MemoReadLock := previous
                    table:Close()
                END TRY
            })
            RETURN

        [Fact];
        PUBLIC METHOD MixedReplacements() AS VOID
            WithMemo(TYPEOF(DBFVFP), 64, {table, info, path =>
                VAR expected := STRING[]{32}
                VAR sizes := <INT>{0, 1, 55, 56, 57, 120, 121, 1024, 70000}
                VAR random := Random{914}
                FOR VAR i := 0 TO expected:Length - 1
                    expected[i] := "start-" + i:ToString()
                    AppendMemo(table, expected[i])
                NEXT
                FOR VAR pass := 1 TO 8
                    FOR VAR i := 1 TO 64
                        VAR row := random:Next(expected:Length)
                        expected[row] := String{(CHAR)(65 + random:Next(26)), sizes[random:Next(sizes:Length)]}
                        Assert.True(table:GoTo((DWORD)(row + 1)))
                        Assert.True(table:PutValue(1, expected[row]))
                        Assert.True(table:GoCold())
                    NEXT
                    Assert.True(table:Close())
                    Assert.Equal(0, (INT)File.ReadAllBytes(path)[523])
                    Assert.True(table:Open(info))
                    FOR VAR i := 0 TO expected:Length - 1
                        CheckMemo(table, i + 1, expected[i])
                    NEXT
                NEXT
            })
            RETURN
    END CLASS
END NAMESPACE
