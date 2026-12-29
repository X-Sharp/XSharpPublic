//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL SEALED CLASS SqlValueRows INHERIT SqlStoredRows<USUAL[]>
    PROTECTED OVERRIDE METHOD Encode(item AS USUAL[]) AS USUAL[]
        RETURN item
    PROTECTED OVERRIDE METHOD Decode(values AS USUAL[]) AS USUAL[]
        RETURN values
END CLASS

INTERNAL SEALED CLASS SqlTupleRows INHERIT SqlStoredRows<LONG[]>
    PROTECTED OVERRIDE METHOD Estimate(item AS LONG[]) AS INT64
        RETURN SqlTemporaryRecordCodec.IntegerBytes * (INT64)item:Length

    PROTECTED OVERRIDE METHOD Encode(item AS LONG[]) AS USUAL[]
        VAR values := USUAL[]{item:Length}
        FOR VAR i := 1 TO item:Length
            values[i] := item[i]
        NEXT
        RETURN values

    PROTECTED OVERRIDE METHOD Decode(values AS USUAL[]) AS LONG[]
        VAR item := LONG[]{values:Length}
        FOR VAR i := 1 TO item:Length
            item[i] := (LONG)values[i]
        NEXT
        RETURN item
END CLASS
INTERNAL SEALED CLASS SqlScalarRows INHERIT SqlStoredRows<USUAL> IMPLEMENTS IList<USUAL>
    PUBLIC PROPERTY IsReadOnly AS LOGIC GET FALSE
    PUBLIC METHOD Contains(item AS USUAL) AS LOGIC
        RETURN SELF:IndexOf(item) >= 0
    PUBLIC METHOD IndexOf(item AS USUAL) AS INT
        FOR VAR i := 0 TO SELF:Count - 1
            IF EqualityComparer<USUAL>.Default:Equals(SELF[i], item)
                RETURN i
            ENDIF
        NEXT
        RETURN -1
    PUBLIC METHOD CopyTo(target AS USUAL[], start AS INT) AS VOID
        FOR VAR i := 1 TO SELF:Count
            target[start + i] := SELF[i - 1]
        NEXT
        RETURN
    PUBLIC METHOD Insert(index AS INT, item AS USUAL) AS VOID
        THROW NotSupportedException{}
    PUBLIC METHOD Remove(item AS USUAL) AS LOGIC
        THROW NotSupportedException{}
    PUBLIC METHOD RemoveAt(index AS INT) AS VOID
        THROW NotSupportedException{}

    PROTECTED OVERRIDE METHOD Encode(item AS USUAL) AS USUAL[]
        RETURN <USUAL>{item}
    PROTECTED OVERRIDE METHOD Decode(values AS USUAL[]) AS USUAL
        RETURN values[1]
END CLASS
END NAMESPACE
