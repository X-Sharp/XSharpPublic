//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.IO

BEGIN NAMESPACE XSharp.IO

/// <summary>Database storage that can start in memory and persist to a file on demand.</summary>
PUBLIC SEALED CLASS DbStream INHERIT Stream
    PRIVATE CONST MemoryLimit := 1024 * 1024 AS INT
    PRIVATE _stream AS Stream

    /// <summary>Start in memory. The file is created on persistence or growth beyond 1 MiB.</summary>
    PUBLIC CONSTRUCTOR(fileName AS STRING)
        IF fileName == NULL
            THROW ArgumentNullException{nameof(fileName)}
        ENDIF
        IF String.IsNullOrWhiteSpace(fileName)
            THROW ArgumentException{"A file name is required", nameof(fileName)}
        ENDIF
        SELF:FileName := Path.GetFullPath(fileName)
        SELF:_stream := MemoryStream{}

    /// <summary>Take ownership of an open XSharp file handle, preserving its position and access mode.</summary>
    PUBLIC CONSTRUCTOR(fileHandle AS IntPtr)
        VAR file := FGetStream(fileHandle)
        IF file == NULL .OR. !file:CanSeek
            THROW ArgumentException{"An open XSharp file handle is required", nameof(fileHandle)}
        ENDIF
        SELF:FileName := file:Name
        SELF:FileHandle := fileHandle
        SELF:_stream := file

    /// <summary>Counts successful writes and length changes through this instance, independent of persistence.</summary>
    PUBLIC PROPERTY Generation AS INT64 AUTO GET PRIVATE SET
    /// <summary>Absolute path of the current or future backing file.</summary>
    PUBLIC PROPERTY FileName AS STRING AUTO GET PRIVATE SET
    /// <summary>Underlying file stream, or NULL while in memory. Owned by this instance.</summary>
    PUBLIC PROPERTY FileStream AS FileStream GET SELF:_stream ASTYPE FileStream
    /// <summary>Registered XSharp handle, or zero while in memory. Owned by this instance.</summary>
    PUBLIC PROPERTY FileHandle AS IntPtr AUTO GET PRIVATE SET
    /// <summary>Whether this stream currently has a backing file.</summary>
    PUBLIC PROPERTY IsPersistent AS LOGIC GET SELF:FileHandle != IntPtr.Zero

    PRIVATE PROPERTY Active AS Stream
        GET
            IF SELF:_stream == NULL
                THROW ObjectDisposedException{nameof(DbStream)}
            ENDIF
            RETURN SELF:_stream
        END GET
    END PROPERTY

    /// <summary>Create the backing file once. On failure retain the memory contents and report the file error.</summary>
    PUBLIC METHOD Persist() AS LOGIC
        IF !(SELF:Active IS MemoryStream VAR memory)
            RETURN TRUE
        ENDIF
        VAR mode := VOFileMode{FO_CREATE | FO_UNBUFFERED, 0}
        mode:FileMode := FileMode.CreateNew
        VAR handle := File.CreateFile(SELF:FileName, mode)
        IF handle == F_ERROR
            RETURN FALSE
        ENDIF
        VAR file := FGetStream(handle)
        TRY
            // WriteTo copies the entire buffer without moving the memory stream's position.
            memory:WriteTo(file)
            file:Flush()
            file:Position := memory:Position
        CATCH failure AS Exception
            TRY
                IF !FClose(handle)
                    file:Dispose()
                ENDIF
                System.IO.File.Delete(SELF:FileName)
            CATCH AS Exception
                // Preserve the original storage error even if cleanup failed.
                NOP
            END TRY
            File.SetErrorState(failure)
            RETURN FALSE
        END TRY
        SELF:_stream := file
        SELF:FileHandle := handle
        memory:Dispose()
        RETURN TRUE

    /// <summary>Obtain the owned file stream, creating it if needed. Returns NULL on creation failure.</summary>
    PUBLIC METHOD GetFileStream() AS FileStream
        RETURN IIF(SELF:Persist(), SELF:FileStream, NULL)

    PRIVATE METHOD EnsureCapacity(memory AS MemoryStream, length AS INT64) AS LOGIC
        IF length > MemoryLimit
            RETURN SELF:Persist()
        ENDIF
        // Grow geometrically like MemoryStream, but never allocate beyond the limit.
        VAR capacity := Math.Max(256, Math.Min(MemoryLimit, memory:Capacity * 2))
        memory:Capacity := Math.Max((INT)length, capacity)
        RETURN TRUE

    /// <summary>Prepare for a write up to the specified length without changing length or position.</summary>
    PUBLIC METHOD SafeEnsureCapacity(requiredLength AS INT64) AS LOGIC
        IF requiredLength < 0 .OR. !SELF:CanWrite
            RETURN FALSE
        ENDIF
        IF SELF:_stream IS MemoryStream VAR memory .AND. requiredLength > memory:Capacity
            TRY
                RETURN SELF:EnsureCapacity(memory, requiredLength)
            CATCH failure AS Exception
                File.SetErrorState(failure)
                RETURN FALSE
            END TRY
        ENDIF
        RETURN TRUE

    PRIVATE METHOD PrepareWrite(size AS INT64, resize := FALSE AS LOGIC) AS Stream
        VAR stream := SELF:Active
        IF !stream:CanWrite
            THROW NotSupportedException{"Stream does not support writing"}
        ENDIF
        IF stream IS MemoryStream VAR memory
            VAR length := IIF(resize, size, memory:Position + size)
            IF length > memory:Capacity .AND. !SELF:EnsureCapacity(memory, length)
                THROW IOException{"Cannot persist " + SELF:FileName, FException()}
            ENDIF
        ENDIF
        RETURN SELF:_stream

    // Some XSharp file streams pass the buffer straight to native I/O.
    PRIVATE STATIC METHOD CheckBuffer(buffer AS BYTE[], offset AS INT, count AS INT) AS VOID
        IF buffer == NULL
            THROW ArgumentNullException{nameof(buffer)}
        ENDIF
        IF offset < 0
            THROW ArgumentOutOfRangeException{nameof(offset)}
        ENDIF
        IF count < 0
            THROW ArgumentOutOfRangeException{nameof(count)}
        ENDIF
        IF offset > buffer:Length - count
            THROW ArgumentException{"Invalid buffer range"}
        ENDIF
        RETURN

    /// <inheritdoc />
    PUBLIC OVERRIDE PROPERTY CanRead AS LOGIC GET SELF:_stream != NULL .AND. SELF:_stream:CanRead
    /// <inheritdoc />
    PUBLIC OVERRIDE PROPERTY CanSeek AS LOGIC GET SELF:_stream != NULL .AND. SELF:_stream:CanSeek
    /// <inheritdoc />
    PUBLIC OVERRIDE PROPERTY CanWrite AS LOGIC GET SELF:_stream != NULL .AND. SELF:_stream:CanWrite
    /// <inheritdoc />
    PUBLIC OVERRIDE PROPERTY Length AS INT64 GET SELF:Active:Length
    /// <inheritdoc />
    PUBLIC OVERRIDE PROPERTY Position AS INT64 GET SELF:Active:Position SET SELF:Active:Position := VALUE

    /// <inheritdoc />
    PUBLIC OVERRIDE METHOD Seek(offset AS INT64, origin AS SeekOrigin) AS INT64
        RETURN SELF:Active:Seek(offset, origin)

    /// <inheritdoc />
    PUBLIC OVERRIDE METHOD SetLength(length AS INT64) AS VOID
        IF length < 0
            THROW ArgumentOutOfRangeException{nameof(length)}
        ENDIF
        VAR stream := SELF:PrepareWrite(length, TRUE)
        VAR changed := stream:Length != length
        stream:SetLength(length)
        IF changed
            SELF:Generation++
        ENDIF

    /// <inheritdoc />
    PUBLIC OVERRIDE METHOD Read(buffer AS BYTE[], offset AS INT, count AS INT) AS INT
        CheckBuffer(buffer, offset, count)
        RETURN SELF:Active:Read(buffer, offset, count)

    /// <inheritdoc />
    PUBLIC OVERRIDE METHOD ReadByte() AS INT
        // The buffered stream implements Read but inherits FileStream's physical ReadByte.
        IF SELF:_stream IS XsBufferedFileStream
            RETURN SUPER:ReadByte()
        ENDIF
        RETURN SELF:Active:ReadByte()

    /// <inheritdoc />
    PUBLIC OVERRIDE METHOD Write(buffer AS BYTE[], offset AS INT, count AS INT) AS VOID
        CheckBuffer(buffer, offset, count)
        IF count == 0 .AND. SELF:_stream IS MemoryStream
            RETURN
        ENDIF
        SELF:PrepareWrite(count):Write(buffer, offset, count)
        IF count > 0
            SELF:Generation++
        ENDIF

    /// <inheritdoc />
    PUBLIC OVERRIDE METHOD WriteByte(value AS BYTE) AS VOID
        SELF:PrepareWrite(1):WriteByte(value)
        SELF:Generation++

    /// <inheritdoc />
    PUBLIC OVERRIDE METHOD Flush() AS VOID
        SELF:Active:Flush()

    /// <summary>Flush file storage, optionally committing to disk. Memory storage remains in memory.</summary>
    PUBLIC METHOD Flush(hardCommit AS LOGIC) AS VOID
        IF SELF:Active IS FileStream VAR file
            file:Flush(hardCommit)
        ENDIF
        RETURN

    /// <summary>Read exactly length bytes at the specified position.</summary>
    PUBLIC METHOD SafeReadAt(pos AS INT64, buffer AS BYTE[], length AS LONG) AS LOGIC
        RETURN length >= 0 .AND. SELF:SafeSetPos(pos) .AND. SELF:SafeRead(buffer, length)

    /// <summary>Return false for a short read or an I/O failure.</summary>
    PUBLIC METHOD SafeRead(buffer AS BYTE[], length AS LONG) AS LOGIC
        RETURN SELF:SafeRead(buffer, length, OUT VAR count) .AND. count == length

    /// <summary>Report the actual count, including zero at EOF, or -1 on failure.</summary>
    PUBLIC METHOD SafeRead(buffer AS BYTE[], length AS LONG, bytesRead OUT LONG) AS LOGIC
        RETURN FileStreamExensions.TryRead(SELF, buffer, length, OUT bytesRead)

    /// <summary>Write at the specified position, returning false on failure.</summary>
    PUBLIC METHOD SafeWriteAt(pos AS INT64, buffer AS BYTE[], length AS LONG) AS LOGIC
        RETURN length >= 0 .AND. SELF:SafeSetPos(pos) .AND. SELF:SafeWrite(buffer, length)

    /// <summary>Write length bytes, returning false on failure.</summary>
    PUBLIC METHOD SafeWrite(buffer AS BYTE[], length AS LONG) AS LOGIC
        RETURN FileStreamExensions.TryWrite(SELF, buffer, length)

    /// <summary>Write a byte, returning false on failure.</summary>
    PUBLIC METHOD SafeWriteByte(value AS BYTE) AS LOGIC
        RETURN FileStreamExensions.TryWriteByte(SELF, value)

    /// <summary>Set the stream position, returning false on failure.</summary>
    PUBLIC METHOD SafeSetPos(offset AS INT64) AS LOGIC
        RETURN FileStreamExensions.TrySetPos(SELF, offset)

    /// <summary>Resize the stream, returning false on failure.</summary>
    PUBLIC METHOD SafeSetLength(length AS INT64) AS LOGIC
        RETURN FileStreamExensions.TrySetLength(SELF, length)

    /// <summary>Lock a range of the backing file. Memory streams cannot be locked.</summary>
    PUBLIC METHOD SafeLock(offset AS INT64, length AS INT64) AS LOGIC
        VAR file := SELF:FileStream
        RETURN file != NULL .AND. offset >= 0 .AND. length > 0 .AND. file:SafeLock(offset, length)

    /// <summary>Unlock a range of the backing file without forcing persistence.</summary>
    PUBLIC METHOD SafeUnlock(offset AS INT64, length AS INT64) AS LOGIC
        VAR file := SELF:FileStream
        RETURN file != NULL .AND. offset >= 0 .AND. length > 0 .AND. file:SafeUnlock(offset, length)

    /// <summary>Close the stream and report any failure closing the registered file handle.</summary>
    PUBLIC METHOD SafeClose() AS LOGIC
        VAR stream := SELF:_stream
        VAR handle := SELF:FileHandle
        SELF:_stream := NULL
        SELF:FileHandle := IntPtr.Zero
        IF handle != IntPtr.Zero .AND. FClose(handle)
            RETURN TRUE
        ENDIF
        stream?:Dispose()
        RETURN handle == IntPtr.Zero

    /// <inheritdoc />
    PROTECTED OVERRIDE METHOD Dispose(disposing AS LOGIC) AS VOID
        IF disposing
            SELF:SafeClose()
        ENDIF
        SUPER:Dispose(disposing)
END CLASS

END NAMESPACE
