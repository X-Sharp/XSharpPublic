//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

// Slots identify the original input sequence, including duplicate materialized rows.
INTERNAL SEALED CLASS SqlTemporaryIndex
    INTERNAL INITONLY Sorted AS SqlSortedIndex
    INTERNAL INITONLY Source AS OBJECT
    INTERNAL INITONLY Records AS IList<LONG>
    INTERNAL INITONLY Keys AS STRING[]
    PRIVATE INITONLY _descending AS LOGIC[]
    INTERNAL PROPERTY Count AS INT GET SELF:Sorted:Count
    INTERNAL PROPERTY MatchLimit AS INT GET SELF:Sorted:MatchLimit

    INTERNAL CONSTRUCTOR(source AS OBJECT, records AS IList<LONG>, keys AS STRING[], sorted AS SqlSortedIndex, descending AS LOGIC[])
        SELF:Source := source
        SELF:Records := records
        SELF:Keys := keys
        SELF:_descending := descending
        SELF:Sorted := sorted
        RETURN

    INTERNAL METHOD SlotAt(ordinal AS INT) AS INT
        RETURN SELF:Sorted:SlotAt(ordinal)

    INTERNAL METHOD TopWithTies(limit AS INT) AS INT
        RETURN SELF:Sorted:TopWithTies(limit)

    // Both point probes and BETWEEN use a half-open interval of sorted slots.
    INTERNAL METHOD Narrow(column AS INT, op AS XTokenType, lower AS USUAL, upper AS USUAL, lo REF INT, hi REF INT) AS VOID
        IF op != XTokenType.LT .AND. op != XTokenType.LTE
            lo := SELF:Sorted:Boundary(column, lower, op == XTokenType.GT, lo, hi)
        ENDIF
        IF op != XTokenType.GT .AND. op != XTokenType.GTE
            hi := SELF:Sorted:Boundary(column, upper, op != XTokenType.LT, lo, hi)
        ENDIF
        RETURN

    INTERNAL METHOD Covers(source AS OBJECT, records AS IList<LONG>, keys AS STRING[], count AS INT, descending AS LOGIC[]) AS LOGIC
        IF !Object.ReferenceEquals(source, SELF:Source) .OR. !Object.ReferenceEquals(records, SELF:Records) .OR. ;
           count != SELF:Count .OR. keys:Length > SELF:Keys:Length .OR. (descending == NULL) != (SELF:_descending == NULL)
            RETURN FALSE
        ENDIF
        FOR VAR i := 1 TO keys:Length
            IF !String.Equals(keys[i], SELF:Keys[i], StringComparison.Ordinal) .OR. ;
               (descending != NULL .AND. (descending:Length != SELF:_descending:Length .OR. descending[i] != SELF:_descending[i]))
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    INTERNAL METHOD Collect(lo AS INT, hi AS INT, rows AS List<LONG>, ordered := FALSE AS LOGIC) AS VOID
        SELF:Sorted:Collect(lo, hi, rows, ordered)
        IF SELF:Records != NULL
            FOR VAR i := 0 TO rows:Count - 1
                rows[i] := SELF:Records[rows[i] - 1]
            NEXT
        ENDIF
        RETURN
END CLASS

END NAMESPACE
