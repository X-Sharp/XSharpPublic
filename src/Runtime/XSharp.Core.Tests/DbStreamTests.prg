//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

#pragma options ("az", ON)
USING System
USING System.IO
USING Xunit
USING DbStream := XSharp.IO.DbStream

BEGIN NAMESPACE XSharp.Core.Tests
    // FError() and FException() are shared by all runtime file operations.
    [Collection("Runtime settings"), Trait("Category", "File IO")];
    PUBLIC CLASS DbStreamTests IMPLEMENTS IDisposable
        PRIVATE CONST Limit := 1024 * 1024 AS INT
        PRIVATE INITONLY _folder := Directory.CreateDirectory(Path.Combine(Path.GetTempPath(), Guid.NewGuid():ToString("N"))) AS DirectoryInfo
        PRIVATE PROPERTY FileName AS STRING GET Path.Combine(SELF:_folder:FullName, "cursor.dbf")

        PUBLIC METHOD Dispose() AS VOID
            SELF:_folder:Delete(TRUE)
            RETURN

        PRIVATE STATIC METHOD CheckMemory(stream AS DbStream) AS VOID
            Assert.False(stream:IsPersistent)
            Assert.Null(stream:FileStream)
            Assert.Equal(IntPtr.Zero, stream:FileHandle)
            RETURN

        PRIVATE STATIC METHOD CheckFile(stream AS DbStream) AS VOID
            Assert.True(stream:IsPersistent)
            Assert.NotEqual(IntPtr.Zero, stream:FileHandle)
            Assert.NotEqual(F_ERROR, stream:FileHandle)
            Assert.NotNull(stream:FileStream)
            Assert.Same(stream:FileStream, FGetStream(stream:FileHandle))
            Assert.Equal(stream:FileName, stream:FileStream:Name)
            RETURN

        [Theory, InlineData(TRUE), InlineData(FALSE)];
        PUBLIC METHOD GenerationCountsOnlySuccessfulChanges(persistent AS LOGIC) AS VOID
            USING VAR stream := DbStream{SELF:FileName}
            IF persistent
                Assert.True(stream:Persist())
            ENDIF
            VAR bytes := <BYTE>{1, 2}
            Assert.True(stream:SafeEnsureCapacity(64))
            Assert.Equal(0L, stream:Generation)
            stream:Write(bytes, 0, 2)
            stream:WriteByte(3)
            Assert.Equal(2L, stream:Generation)
            Assert.True(stream:SafeWriteAt(0, bytes, 2))
            Assert.True(stream:SafeWriteByte(4))
            Assert.True(stream:SafeWrite(bytes, 2))
            Assert.Equal(5L, stream:Generation)
            stream:SetLength(5)
            stream:Write(bytes, 0, 0)
            Assert.False(stream:SafeWrite(bytes, 3))
            Assert.True(stream:SafeReadAt(0, bytes, 2))
            stream:Flush(TRUE)
            Assert.True(stream:Persist())
            stream:FileStream:WriteByte(7)
            Assert.Equal(5L, stream:Generation)
            stream:SetLength(1)
            Assert.True(stream:SafeSetLength(Limit + 1))
            Assert.Equal(7L, stream:Generation)
            Assert.True(stream:SafeClose())
            Assert.False(stream:CanRead)
            Assert.True(stream:SafeClose())
            RETURN

        [Fact];
        PUBLIC METHOD SafeCloseReportsAnInvalidatedHandle() AS VOID
            USING VAR stream := DbStream{FCreate(SELF:FileName)}
            Assert.True(FClose(stream:FileHandle))
            Assert.False(stream:SafeClose())
            Assert.False(stream:CanRead)
            RETURN

        [Fact];
        PUBLIC METHOD RelativeNameIsResolvedWithoutCreatingFile() AS VOID
            VAR name := Guid.NewGuid():ToString("N") + ".dbf"
            USING VAR stream := DbStream{name}
            Assert.Equal(Path.GetFullPath(name), stream:FileName)
            Assert.False(File.Exists(stream:FileName))
            RETURN

        [Fact];
        PUBLIC METHOD MemorySupportsRandomAccessWithoutCreatingAFile() AS VOID
            BEGIN USING VAR stream := DbStream{SELF:FileName}
                Assert.Equal(SELF:FileName, stream:FileName)
                Assert.True(stream:CanRead .AND. stream:CanWrite .AND. stream:CanSeek)
                Assert.Equal(-1, stream:ReadByte())
                stream:Write(<BYTE>{0, 255, 1, 2}, 1, 3)
                Assert.Equal(1L, stream:Seek(-2, SeekOrigin.End))
                stream:WriteByte(3)
                stream:SetLength(2)
                stream:Seek(2, SeekOrigin.Current)
                stream:WriteByte(26)
                stream:Flush()
                stream:Flush(TRUE)
                Assert.Equal(5L, stream:Length)
                stream:Seek(0, SeekOrigin.Begin)
                VAR bytes := BYTE[]{7}
                Assert.Equal(5, stream:Read(bytes, 1, 6))
                Assert.Equal<BYTE>(<BYTE>{0, 255, 3, 0, 0, 26, 0}, bytes)
                Assert.Equal(0, stream:Read(bytes, 0, 1))
                stream:SetLength(0)
                stream:WriteByte(99)
                Assert.Equal(1L, stream:Length)
                CheckMemory(stream)
                Assert.False(File.Exists(SELF:FileName))
            END USING
            Assert.False(File.Exists(SELF:FileName))
            RETURN

        [Fact];
        PUBLIC METHOD PersistPreservesDataPositionAndHandle() AS VOID
            LOCAL handle AS IntPtr
            BEGIN USING VAR stream := DbStream{SELF:FileName}
                stream:Write(<BYTE>{0, 1, 255}, 0, 3)
                stream:Position := 1
                Assert.True(stream:Persist())
                CheckFile(stream)
                handle := stream:FileHandle
                Assert.True(stream:Persist())
                Assert.Equal(handle, stream:FileHandle)
                Assert.Equal(1L, stream:Position)
                Assert.Equal(3L, stream:Length)
                Assert.Equal(1U, FWrite3(handle, <BYTE>{26}, 1))
                Assert.Equal(255, stream:ReadByte())
                stream:Flush(TRUE)
            END USING
            Assert.Null(FGetStream(handle))
            Assert.Equal<BYTE>(<BYTE>{0, 26, 255}, File.ReadAllBytes(SELF:FileName))
            RETURN

        [Fact];
        PUBLIC METHOD EmptyStreamPersistsWithPositionBeyondEnd() AS VOID
            BEGIN USING VAR stream := DbStream{SELF:FileName}
                stream:Position := Limit + 10
                stream:Write(BYTE[]{0}, 0, 0)
                CheckMemory(stream)
                Assert.True(stream:Persist())
                Assert.Equal(0L, stream:Length)
                Assert.Equal((INT64)Limit + 10, stream:Position)
            END USING
            Assert.Empty(File.ReadAllBytes(SELF:FileName))
            RETURN

        [Theory, InlineData("Write"), InlineData("WriteByte"), InlineData("SetLength")];
        PUBLIC METHOD OnlyGrowthPastOneMiBPersists(operation AS STRING) AS VOID
            USING VAR stream := DbStream{SELF:FileName}
            stream:SetLength(Limit - 1)
            CheckMemory(stream)
            stream:SetLength(Limit)
            stream:Position := Limit - 1
            stream:WriteByte(42)
            stream:Position := Limit - 2
            stream:Write(<BYTE>{7, 42}, 0, 2)
            CheckMemory(stream)
            Assert.False(File.Exists(SELF:FileName))
            IF operation == "Write"
                stream:Position := Limit - 1
                stream:Write(<BYTE>{0, 42, 8}, 1, 2)
            ELSEIF operation == "WriteByte"
                stream:WriteByte(8)
            ELSE
                stream:SetLength(Limit + 1)
                Assert.Equal((INT64)Limit, stream:Position)
            ENDIF
            CheckFile(stream)
            Assert.Equal((INT64)Limit + 1, stream:Length)
            stream:Position := Limit - 2
            Assert.Equal(7, stream:ReadByte())
            Assert.Equal(42, stream:ReadByte())
            Assert.Equal(IIF(operation == "SetLength", 0, 8), stream:ReadByte())
            stream:SetLength(1)
            CheckFile(stream)
            RETURN

        [Fact];
        PUBLIC METHOD FirstWriteCanExceedLimit() AS VOID
            VAR data := BYTE[]{Limit + 1}
            Random{42}:NextBytes(data)
            BEGIN USING VAR stream := DbStream{SELF:FileName}
                stream:Write(data, 0, data:Length)
                CheckFile(stream)
                Assert.Equal((INT64)data:Length, stream:Position)
            END USING
            Assert.True(System.Linq.Enumerable.SequenceEqual(data, File.ReadAllBytes(SELF:FileName)))
            RETURN

        [Fact];
        PUBLIC METHOD MixedOperationsMatchMemoryStreamAcrossPersistence() AS VOID
            USING VAR expected := MemoryStream{}
            VAR random := Random{4201}
            VAR data := BYTE[]{16386}
            BEGIN USING VAR stream := DbStream{SELF:FileName}
                FOR LOCAL stepIndex := 1 AS INT TO 80
                    random:NextBytes(data)
                    VAR offset := random:Next(0, 3)
                    expected:Write(data, offset, 16384)
                    stream:Write(data, offset, 16384)
                    VAR back := random:Next(1, 1024)
                    Assert.Equal(expected:Seek(-back, SeekOrigin.Current), stream:Seek(-back, SeekOrigin.Current))
                    Assert.Equal(expected:ReadByte(), stream:ReadByte())
                    expected:WriteByte(data[0])
                    stream:WriteByte(data[0])
                    Assert.Equal(expected:Seek(0, SeekOrigin.End), stream:Seek(0, SeekOrigin.End))
                    Assert.Equal(stepIndex > 64, stream:IsPersistent)
                NEXT
            END USING
            Assert.True(System.Linq.Enumerable.SequenceEqual(expected:ToArray(), File.ReadAllBytes(SELF:FileName)))
            RETURN

        [Fact];
        PUBLIC METHOD FailedPersistencePreservesExistingFileAndAllowsRetry() AS VOID
            File.WriteAllText(SELF:FileName, "unrelated")
            BEGIN USING VAR stream := DbStream{SELF:FileName}
                stream:WriteByte(123)
                Assert.False(stream:Persist())
                Assert.NotEqual(0U, FError())
                Assert.NotNull(FException())
                CheckMemory(stream)
                Assert.Equal(1L, stream:Position)
                Assert.Equal("unrelated", File.ReadAllText(SELF:FileName))
                File.Delete(SELF:FileName)
                Assert.True(stream:Persist())
            END USING
            Assert.Equal<BYTE>(<BYTE>{123}, File.ReadAllBytes(SELF:FileName))
            RETURN

        [Fact];
        PUBLIC METHOD FailedAutomaticPersistenceLeavesMemoryUsable() AS VOID
            VAR folder := Path.Combine(SELF:_folder:FullName, "missing")
            USING VAR stream := DbStream{Path.Combine(folder, "cursor.dbf")}
            stream:WriteByte(33)
            stream:Position := Limit
            Assert.ThrowsAny<IOException>({ => stream:WriteByte(44) })
            Assert.ThrowsAny<IOException>({ => stream:Write(<BYTE>{44}, 0, 1) })
            Assert.ThrowsAny<IOException>({ => stream:SetLength(Limit + 1) })
            CheckMemory(stream)
            Assert.Equal((INT64)Limit, stream:Position)
            Assert.Equal(1L, stream:Length)
            stream:Position := 0
            Assert.Equal(33, stream:ReadByte())
            Assert.Equal(1L, stream:Generation)
            Directory.CreateDirectory(folder)
            stream:Position := Limit
            stream:WriteByte(44)
            Assert.Equal(2L, stream:Generation)
            CheckFile(stream)
            stream:Position := Limit
            Assert.Equal(44, stream:ReadByte())
            RETURN

        [Fact];
        PUBLIC METHOD ExistingHandleIsOwnedWithoutReopening() AS VOID
            File.WriteAllBytes(SELF:FileName, <BYTE>{1, 2})
            VAR handle := FOpen(SELF:FileName, FO_READWRITE | FO_EXCLUSIVE | FO_UNBUFFERED)
            Assert.NotEqual(F_ERROR, handle)
            FSeek3(handle, 1, FS_SET)
            BEGIN USING VAR stream := DbStream{handle}
                CheckFile(stream)
                Assert.True(stream:Persist())
                Assert.Equal(handle, stream:FileHandle)
                Assert.Equal(1L, stream:Position)
                stream:WriteByte(3)
            END USING
            Assert.Null(FGetStream(handle))
            Assert.Equal<BYTE>(<BYTE>{1, 3}, File.ReadAllBytes(SELF:FileName))
            Assert.Throws<ArgumentException>({ => DbStream{handle} })
            RETURN

        [Fact];
        PUBLIC METHOD CreatedHandleReadsPendingWrites() AS VOID
            USING VAR stream := DbStream{FCreate(SELF:FileName)}
            stream:WriteByte(42)
            stream:Position := 0
            Assert.Equal(42, stream:ReadByte())
            Assert.Equal(1L, stream:Position)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD ReadOnlyHandleRejectsWrites(unbuffered AS LOGIC) AS VOID
            File.WriteAllBytes(SELF:FileName, <BYTE>{1, 2})
            VAR mode := FO_READ | FO_EXCLUSIVE | IIF(unbuffered, FO_UNBUFFERED, 0)
            BEGIN USING VAR stream := DbStream{FOpen(SELF:FileName, (DWORD)mode)}
                CheckFile(stream)
                Assert.False(stream:CanWrite)
                Assert.True(stream:CanRead)
                Assert.Equal(1, stream:ReadByte())
                Assert.Throws<NotSupportedException>({ => stream:WriteByte(7) })
                Assert.Throws<NotSupportedException>({ => stream:Write(<BYTE>{7}, 0, 1) })
                Assert.Throws<NotSupportedException>({ => stream:SetLength(0) })
            END USING
            Assert.Equal<BYTE>(<BYTE>{1, 2}, File.ReadAllBytes(SELF:FileName))
            RETURN

        [Fact];
        PUBLIC METHOD RejectInvalidInputsBeforePersisting() AS VOID
            Assert.Throws<ArgumentNullException>({ => DbStream{(STRING)NULL} })
            Assert.Throws<ArgumentException>({ => DbStream{""} })
            Assert.Throws<ArgumentException>({ => DbStream{IntPtr.Zero} })
            Assert.Throws<ArgumentException>({ => DbStream{F_ERROR} })
            USING VAR stream := DbStream{SELF:FileName}
            stream:Position := Limit
            Assert.Throws<ArgumentNullException>({ => stream:Write(NULL, 0, 1) })
            Assert.ThrowsAny<ArgumentException>({ => stream:Write(BYTE[]{1}, -1, 1) })
            Assert.ThrowsAny<ArgumentException>({ => stream:Write(BYTE[]{1}, 0, -1) })
            Assert.ThrowsAny<ArgumentException>({ => stream:Write(BYTE[]{1}, 1, 1) })
            Assert.ThrowsAny<ArgumentException>({ => stream:Write(BYTE[]{1}, Int32.MaxValue, 2) })
            Assert.ThrowsAny<ArgumentException>({ => stream:Read(BYTE[]{1}, 0, 2) })
            Assert.Throws<ArgumentOutOfRangeException>({ => stream:SetLength(-1) })
            CheckMemory(stream)
            Assert.Equal((INT64)Limit, stream:Position)
            Assert.Equal(0L, stream:Length)
            Assert.False(File.Exists(SELF:FileName))
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD DisposeIsIdempotent(persistent AS LOGIC) AS VOID
            VAR stream := DbStream{SELF:FileName}
            IF persistent
                Assert.True(stream:Persist())
            ENDIF
            stream:Dispose()
            stream:Dispose()
            Assert.False(stream:CanRead .OR. stream:CanWrite .OR. stream:CanSeek)
            Assert.Throws<ObjectDisposedException>({ => stream:Persist() })
            Assert.Throws<ObjectDisposedException>({ => stream:ReadByte() })
            Assert.Throws<ObjectDisposedException>({ => stream:WriteByte(1) })
            Assert.Equal(persistent, File.Exists(SELF:FileName))
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD SafeRandomAccessAndShortReads(persistent AS LOGIC) AS VOID
            USING VAR stream := DbStream{SELF:FileName}
            IF persistent
                Assert.True(stream:Persist())
            ENDIF
            Assert.True(stream:SafeWrite(<BYTE>{0, 255, 7}, 3))
            Assert.True(stream:SafeWriteAt(1, <BYTE>{42}, 1))
            Assert.True(stream:SafeWriteByte(26))
            Assert.True(stream:SafeSetLength(4))
            VAR bytes := BYTE[]{4}
            Assert.True(stream:SafeReadAt(0, bytes, 4))
            Assert.Equal<BYTE>(<BYTE>{0, 42, 26, 0}, bytes)
            Assert.True(stream:SafeSetPos(1))
            Assert.True(stream:SafeRead(bytes, 1))
            Assert.Equal(42, (INT)bytes[0])
            Assert.True(stream:SafeRead(bytes, 4, OUT VAR count))
            Assert.Equal(2, count)
            Assert.Equal(26, (INT)bytes[0])
            Assert.True(stream:SafeRead(bytes, 4, OUT count))
            Assert.Equal(0, count)
            Assert.False(stream:SafeRead(bytes, 1))
            Assert.True(stream:SafeRead(bytes, 0))
            Assert.False(stream:SafeReadAt(2, bytes, 3))
            Assert.Equal(4L, stream:Position)
            Assert.Equal(persistent, stream:IsPersistent)
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD CapacityAndFileRequestsPreserveData(requestFile AS LOGIC) AS VOID
            USING VAR stream := DbStream{SELF:FileName}
            stream:Write(<BYTE>{42, 26}, 0, 2)
            stream:Position := 1
            Assert.True(stream:SafeEnsureCapacity(Limit))
            Assert.True(stream:SafeEnsureCapacity(0))
            Assert.Equal(2L, stream:Length)
            Assert.Equal(1L, stream:Position)
            CheckMemory(stream)
            Assert.False(File.Exists(SELF:FileName))

            File.WriteAllText(SELF:FileName, "unrelated")
            IF requestFile
                Assert.Null(stream:GetFileStream())
            ELSE
                Assert.False(stream:SafeEnsureCapacity(Limit + 1))
            ENDIF
            Assert.NotNull(FException())
            CheckMemory(stream)
            Assert.Equal("unrelated", File.ReadAllText(SELF:FileName))
            File.Delete(SELF:FileName)
            IF requestFile
                Assert.NotNull(stream:GetFileStream())
            ELSE
                Assert.True(stream:SafeEnsureCapacity(Limit + 1))
            ENDIF
            CheckFile(stream)
            Assert.True(stream:SafeEnsureCapacity(Int64.MaxValue))
            Assert.Same(stream:FileStream, stream:GetFileStream())
            Assert.Equal(2L, stream:Length)
            Assert.Equal(1L, stream:Position)
            Assert.Equal(26, stream:ReadByte())
            RETURN

        [Fact];
        PUBLIC METHOD SafeGrowthFailureRetainsDataAndCanRetry() AS VOID
            File.WriteAllText(SELF:FileName, "unrelated")
            USING VAR stream := DbStream{SELF:FileName}
            Assert.True(stream:SafeWriteAt(Limit - 1, <BYTE>{42}, 1))
            CheckMemory(stream)
            Assert.False(stream:SafeWriteByte(7))
            Assert.False(stream:SafeWrite(<BYTE>{7}, 1))
            Assert.False(stream:SafeSetLength(Limit + 1))
            Assert.False(stream:SafeWriteAt(Limit - 1, <BYTE>{0, 0}, 2))
            Assert.NotEqual(0U, FError())
            Assert.NotNull(FException())
            Assert.Equal("unrelated", File.ReadAllText(SELF:FileName))
            CheckMemory(stream)
            Assert.Equal((INT64)Limit, stream:Length)
            VAR bytes := BYTE[]{2}
            Assert.True(stream:SafeReadAt(Limit - 1, bytes, 1))
            Assert.Equal(42, (INT)bytes[0])
            File.Delete(SELF:FileName)
            Assert.True(stream:SafeWriteByte(7))
            CheckFile(stream)
            Assert.True(stream:SafeReadAt(Limit - 1, bytes, 2))
            Assert.Equal<BYTE>(<BYTE>{42, 7}, bytes)
            RETURN

        [Fact];
        PUBLIC METHOD SafeOperationsRejectInvalidArgumentsWithoutPersisting() AS VOID
            USING VAR stream := DbStream{SELF:FileName}
            VAR bytes := BYTE[]{1}
            Assert.False(stream:SafeSetPos(-1))
            Assert.False(stream:SafeSetLength(-1))
            Assert.False(stream:SafeEnsureCapacity(-1))
            Assert.False(stream:SafeReadAt(-1, bytes, 1))
            Assert.False(stream:SafeWriteAt(-1, bytes, 1))
            Assert.False(stream:SafeRead(bytes, -1))
            Assert.False(stream:SafeRead(NULL, 1, OUT VAR count))
            Assert.Equal(-1, count)
            Assert.False(stream:SafeRead(bytes, 2, OUT count))
            Assert.Equal(-1, count)
            Assert.False(stream:SafeWrite(NULL, 1))
            Assert.False(stream:SafeWrite(bytes, -1))
            Assert.False(stream:SafeWriteAt(Limit, bytes, 2))
            Assert.Equal(0L, stream:Length)
            CheckMemory(stream)
            RETURN

        [Fact];
        PUBLIC METHOD SafeWritesRespectReadOnlyHandles() AS VOID
            File.WriteAllBytes(SELF:FileName, <BYTE>{42})
            BEGIN USING VAR stream := DbStream{FOpen(SELF:FileName, FO_READ | FO_EXCLUSIVE)}
                Assert.False(stream:SafeWriteByte(7))
                Assert.False(stream:SafeWrite(<BYTE>{7}, 1))
                Assert.False(stream:SafeWriteAt(0, <BYTE>{7}, 1))
                Assert.False(stream:SafeSetLength(0))
                Assert.False(stream:SafeEnsureCapacity(1))
                Assert.Equal(0L, stream:Generation)
                Assert.Same(stream:FileStream, stream:GetFileStream())
                VAR bytes := BYTE[]{1}
                Assert.True(stream:SafeReadAt(0, bytes, 1))
                Assert.Equal(42, (INT)bytes[0])
            END USING
            Assert.Equal<BYTE>(<BYTE>{42}, File.ReadAllBytes(SELF:FileName))
            RETURN

        [Fact];
        PUBLIC METHOD SharedLockReportsContention() AS VOID
            File.WriteAllBytes(SELF:FileName, <BYTE>{42})
            USING VAR stream := DbStream{FOpen(SELF:FileName, FO_READWRITE | FO_SHARED)}
            USING VAR blocker := FileStream{SELF:FileName, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
            blocker:Lock(0, 1)
            TRY
                VAR failure := Assert.Throws<IOException>({ => stream:FileStream:Lock(0, 1) })
                Assert.Equal(33, failure:HResult & 65535)
                Assert.True(NetErr())
            FINALLY
                blocker:Unlock(0, 1)
                NetErr(FALSE)
            END TRY
            Assert.True(stream:SafeLock(0, 1))
            Assert.True(stream:SafeUnlock(0, 1))
            RETURN

        [Fact];
        PUBLIC METHOD SafeLocksAndFileStreamExtensionsShareTheBackingFile() AS VOID
            USING VAR stream := DbStream{SELF:FileName}
            Assert.False(stream:SafeLock(0, 1))
            Assert.False(stream:SafeUnlock(0, 1))
            CheckMemory(stream)
            Assert.True(stream:Persist())
            VAR file := stream:FileStream
            Assert.True(file:SafeWriteAt(0, <BYTE>{42}, 1))
            Assert.True(stream:SafeLock(0, 1))
            Assert.True(file:SafeUnlock(0, 1))
            Assert.True(file:SafeLock(0, 1))
            Assert.True(stream:SafeUnlock(0, 1))
            Assert.True(stream:SafeWriteAt(1, <BYTE>{26}, 1))
            VAR bytes := BYTE[]{2}
            Assert.True(file:SafeReadAt(0, bytes, 2))
            Assert.Equal<BYTE>(<BYTE>{42, 26}, bytes)
            RETURN

        [Fact];
        PUBLIC METHOD SafeOperationsFailAfterDisposal() AS VOID
            VAR stream := DbStream{SELF:FileName}
            stream:Dispose()
            VAR bytes := BYTE[]{1}
            Assert.False(stream:SafeReadAt(0, bytes, 1))
            Assert.False(stream:SafeRead(bytes, 1))
            Assert.False(stream:SafeRead(bytes, 1, OUT VAR count))
            Assert.Equal(-1, count)
            Assert.False(stream:SafeWriteAt(0, bytes, 1))
            Assert.False(stream:SafeWrite(bytes, 1))
            Assert.False(stream:SafeWriteByte(0))
            Assert.False(stream:SafeSetPos(0))
            Assert.False(stream:SafeSetLength(0))
            Assert.False(stream:SafeEnsureCapacity(1))
            Assert.False(stream:SafeLock(0, 1))
            Assert.False(stream:SafeUnlock(0, 1))
            RETURN
    END CLASS
END NAMESPACE
