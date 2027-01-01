// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.

USING System
USING System.Collections.Generic
USING System.Runtime.ExceptionServices
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STRUCTURE SqlUpdateMatch
    INTERNAL Record AS LONG
    INTERNAL SourceRow AS LONG[]
    INTERNAL Scalar AS USUAL
    INTERNAL Failure AS ExceptionDispatchInfo
END STRUCTURE

INTERNAL SEALED CLASS SqlUpdateMatches INHERIT SqlStoredRows<SqlUpdateMatch>
    // Preparation stops at the first assignment failure. Keep that exception
    // intact, including its stack, until the corresponding write is reached.
    PRIVATE _failure AS ExceptionDispatchInfo

    PROTECTED OVERRIDE METHOD Encode(item AS SqlUpdateMatch) AS USUAL[]
        VAR count := item:SourceRow?:Length ?? 0
        VAR values := USUAL[]{3 + count}
        values[1] := item:Record
        values[2] := item:Scalar
        values[3] := item:Failure != NULL
        IF item:Failure != NULL
            SELF:_failure := item:Failure
        ENDIF
        FOR VAR i := 1 TO count
            values[i + 3] := item:SourceRow[i]
        NEXT
        RETURN values

    PROTECTED OVERRIDE METHOD Decode(values AS USUAL[]) AS SqlUpdateMatch
        VAR item := SqlUpdateMatch{}{Record := (LONG)values[1], Scalar := values[2]}
        IF (LOGIC)values[3]
            item:Failure := SELF:_failure
        ENDIF
        IF values:Length > 3
            item:SourceRow := LONG[]{values:Length - 3}
            FOR VAR i := 1 TO item:SourceRow:Length
                item:SourceRow[i] := (LONG)values[i + 3]
            NEXT
        ENDIF
        RETURN item
END CLASS

INTERNAL SEALED CLASS SqlDeleteMatches INHERIT SqlStoredRows<LONG>
    PROTECTED OVERRIDE METHOD Encode(item AS LONG) AS USUAL[]
        RETURN <USUAL>{item}
    PROTECTED OVERRIDE METHOD Decode(values AS USUAL[]) AS LONG
        RETURN (LONG)values[1]
END CLASS

END NAMESPACE
