//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Threading

BEGIN NAMESPACE XSharp.Data.Sql

// SQL supplies the value comparison. The same directions and tie rules apply
// to sorted runs, their merge and the final index.
INTERNAL SEALED CLASS SqlSortKeys
    INTERNAL INITONLY Width AS INT
    INTERNAL PROPERTY Ordered AS LOGIC GET SELF:_descending != NULL
    PRIVATE INITONLY _descending AS LOGIC[]
    PRIVATE INITONLY _compare AS Func<USUAL, USUAL, LOGIC, INT>

    INTERNAL CONSTRUCTOR(width AS INT, descending AS LOGIC[], compare AS Func<USUAL, USUAL, LOGIC, INT>)
        SELF:Width := width
        SELF:_descending := descending
        SELF:_compare := compare
        RETURN

    INTERNAL METHOD CompareValue(a AS USUAL, b AS USUAL) AS INT
        RETURN SELF:_compare(a, b, FALSE)

    INTERNAL METHOD CompareColumn(a AS USUAL, b AS USUAL, column AS INT) AS INT
        VAR cmp := SELF:_compare(a, b, SELF:_descending != NULL)
        RETURN IIF(SELF:_descending != NULL .AND. SELF:_descending[column], -cmp, cmp)

    INTERNAL METHOD CompareKeys(a AS USUAL[], b AS USUAL[]) AS INT
        FOR VAR i := 1 TO a:Length
            VAR cmp := SELF:CompareColumn(a[i], b[i], i)
            IF cmp != 0
                RETURN cmp
            ENDIF
        NEXT
        RETURN 0

END CLASS

INTERNAL ABSTRACT CLASS SqlSortedIndex
    INTERNAL Resource AS SqlTemporaryResource
    INTERNAL INITONLY Rules AS SqlSortKeys
    INTERNAL INITONLY Count AS INT
    PRIVATE _selected AS LOGIC[]
    INTERNAL Bytes AS INT64
    INTERNAL MatchLimit := Int32.MaxValue AS INT
    INTERNAL VIRTUAL PROPERTY IsDisk AS LOGIC GET FALSE

    INTERNAL CONSTRUCTOR(rules AS SqlSortKeys, count AS INT)
        SELF:Rules := rules
        SELF:Count := count
        RETURN

    INTERNAL ABSTRACT METHOD SlotAt(ordinal AS INT) AS INT
    INTERNAL ABSTRACT METHOD TopWithTies(limit AS INT) AS INT
    INTERNAL ABSTRACT METHOD Boundary(column AS INT, val AS USUAL, after AS LOGIC, lo AS INT, hi AS INT) AS INT

    INTERNAL METHOD Collect(lo AS INT, hi AS INT, rows AS List<LONG>, ordered := FALSE AS LOGIC) AS VOID
        rows:Clear()
        IF SELF:MatchLimit == Int32.MaxValue .AND. !ordered .AND. hi - lo > (SELF:Count >> 3)
            // Preserve input order for broad spans without sorting a large result on every probe.
            SELF:_selected ??= LOGIC[]{SELF:Count}
            FOR VAR i := lo TO hi - 1
                SELF:_selected[SELF:SlotAt(i)] := TRUE
            NEXT
            FOR VAR slot := 1 TO SELF:_selected:Length
                IF SELF:_selected[slot]
                    rows:Add(slot)
                    SELF:_selected[slot] := FALSE
                ENDIF
            NEXT
        ELSE
            FOR VAR i := lo TO hi - 1
                rows:Add(SELF:SlotAt(i))
            NEXT
            IF !ordered
                rows:Sort()
            ENDIF
        ENDIF
        RETURN
END CLASS
END NAMESPACE
