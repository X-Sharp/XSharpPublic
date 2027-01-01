USING System
USING System.IO
USING System.Reflection
USING XSharp.RDD

BEGIN NAMESPACE XSharp.TestSupport

    // Keep a lock-capable stream while failing a DBF header or old FPT block write.
    INTERNAL SEALED CLASS StorageWriteFault IMPLEMENTS IDisposable
        PRIVATE INITONLY _stream AS XSharp.IO.DbStream
        PRIVATE INITONLY _field AS FieldInfo
        PRIVATE INITONLY _original AS FileStream
        PRIVATE INITONLY _fault AS BlockWriteFault

        PRIVATE CONSTRUCTOR(stream AS XSharp.IO.DbStream, offset AS INT64)
            VAR flags := BindingFlags.Instance | BindingFlags.NonPublic
            SELF:_stream := stream
            SELF:_field := TYPEOF(XSharp.IO.DbStream):GetField("_stream", flags)
            SELF:_original := (FileStream)SELF:_field:GetValue(SELF:_stream)
            SELF:_original:Flush()
            SELF:_fault := BlockWriteFault{SELF:_original:Name, offset}
            SELF:_field:SetValue(SELF:_stream, SELF:_fault)

        INTERNAL STATIC METHOD MemoBlock(table AS DBF, block AS INT) AS StorageWriteFault
            VAR stream := GetStream(table, "MemoStream")
            VAR header := BYTE[]{8}
            VAR position := stream:Position
            stream:Position := 0
            stream:Read(header, 0, header:Length)
            stream:Position := position
            VAR blockSize := (INT)(BYTE)header:GetValue(6) * 256 + (BYTE)header:GetValue(7)
            RETURN StorageWriteFault{stream, (INT64)block * blockSize}

        INTERNAL STATIC METHOD Header(table AS DBF) AS StorageWriteFault
            VAR flags := BindingFlags.Instance | BindingFlags.NonPublic
            VAR header := TYPEOF(DBF):GetProperty("Header", flags):GetValue(table)
            VAR day := header:GetType():GetProperty("Day")
            day:SetValue(header, Convert.ChangeType(0, day:PropertyType))
            RETURN StorageWriteFault{GetStream(table, "Stream"), 0}

        PRIVATE STATIC METHOD GetStream(table AS DBF, name AS STRING) AS XSharp.IO.DbStream
            VAR flags := BindingFlags.Instance | BindingFlags.NonPublic
            RETURN (XSharp.IO.DbStream)TYPEOF(DBF):GetProperty(name, flags):GetValue(table)

        INTERNAL PROPERTY Attempts AS INT GET SELF:_fault:Attempts

        PUBLIC METHOD Dispose() AS VOID
            SELF:_field:SetValue(SELF:_stream, SELF:_original)
            SELF:_fault:Dispose()

        PRIVATE SEALED CLASS BlockWriteFault INHERIT FileStream
            PRIVATE INITONLY _offset AS INT64
            INTERNAL PROPERTY Attempts AS INT AUTO GET PRIVATE SET

            INTERNAL CONSTRUCTOR(fileName AS STRING, offset AS INT64)
                SUPER(fileName, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite)
                SELF:_offset := offset

            PUBLIC OVERRIDE METHOD Write(buffer AS BYTE[], offset AS INT, count AS INT) AS VOID
                IF SELF:Position == SELF:_offset
                    SELF:Attempts++
                    THROW IOException{"Injected storage cleanup write failure"}
                ENDIF
                SUPER:Write(buffer, offset, count)
        END CLASS
    END CLASS

END NAMESPACE
