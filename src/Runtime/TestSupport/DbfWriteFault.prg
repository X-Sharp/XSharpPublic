USING System.IO
USING System.Reflection
USING XSharp.RDD

BEGIN NAMESPACE XSharp.TestSupport

    // Fail the record save, leaving the initial blank append and companion files writable.
    INTERNAL SEALED CLASS DbfWriteFault INHERIT MemoryStream
        PRIVATE INITONLY _table AS DBF
        PRIVATE INITONLY _buffer AS InputBuffer
        PRIVATE INITONLY _field AS FieldInfo
        PRIVATE INITONLY _stream AS Stream
        PRIVATE _remaining AS INT
        INTERNAL PROPERTY Attempts AS INT AUTO GET PRIVATE SET
        INTERNAL INITONLY Failure := IOException{"Injected DBF record write failure"} AS IOException

        INTERNAL CONSTRUCTOR(table AS DBF, failures := 1 AS INT)
            VAR flags := BindingFlags.Instance | BindingFlags.NonPublic
            SELF:_table := table
            SELF:_remaining := failures
            SELF:_buffer := (InputBuffer)TYPEOF(DBF):GetField("_inBuffer", flags):GetValue(table)
            SELF:_field := TYPEOF(InputBuffer):GetField("_stream", flags)
            SELF:_stream := (Stream)SELF:_field:GetValue(SELF:_buffer)
            SELF:_field:SetValue(SELF:_buffer, SELF)

        PUBLIC OVERRIDE METHOD Read(buffer AS BYTE[], offset AS INT, count AS INT) AS INT
            SELF:_stream:Position := SELF:Position
            RETURN SELF:_stream:Read(buffer, offset, count)

        PUBLIC OVERRIDE METHOD Write(buffer AS BYTE[], offset AS INT, count AS INT) AS VOID
            SELF:Attempts++
            IF SELF:_table:IsHot .AND. SELF:_remaining > 0
                SELF:_remaining--
                THROW SELF:Failure
            ENDIF
            SELF:_stream:Position := SELF:Position
            SELF:_stream:Write(buffer, offset, count)
            RETURN

        PROTECTED OVERRIDE METHOD Dispose(disposing AS LOGIC) AS VOID
            IF disposing
                SELF:_field:SetValue(SELF:_buffer, SELF:_stream)
            ENDIF
            SUPER:Dispose(disposing)
            RETURN
    END CLASS

END NAMESPACE
