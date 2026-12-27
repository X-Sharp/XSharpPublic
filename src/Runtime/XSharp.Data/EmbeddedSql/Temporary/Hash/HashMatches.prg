//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic

BEGIN NAMESPACE XSharp.Data.Sql

// The representative still passes through normal positioning and predicate checks.
INTERNAL CLASS SqlMatchCount
    INTERNAL First AS LONG
    INTERNAL Matches AS LONG

    INTERNAL METHOD Add(recordNumber AS LONG) AS VOID
        IF SELF:Matches == 0
            SELF:First := recordNumber
        ENDIF
        SELF:Matches++
        RETURN
END CLASS

INTERNAL CLASS SqlHashEntry INHERIT SqlMatchCount
    INTERNAL Rows AS List<LONG>

    INTERNAL VIRTUAL METHOD GetRows(single AS List<LONG>) AS IReadOnlyList<LONG>
        IF SELF:Rows != NULL
            RETURN SELF:Rows
        ENDIF
        single:Add(SELF:First)
        RETURN single

    INTERNAL VIRTUAL METHOD Append(row AS LONG, countOnly AS LOGIC) AS VOID
        IF SELF:Matches > 0 .AND. !countOnly
            IF SELF:Rows == NULL
                SELF:Rows := List<LONG>{}
                SELF:Rows:Add(SELF:First)
            ENDIF
            SELF:Rows:Add(row)
        ENDIF
        SELF:Add(row)
        RETURN
END CLASS
END NAMESPACE
