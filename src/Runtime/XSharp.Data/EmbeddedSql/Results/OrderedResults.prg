//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL SEALED PARTIAL CLASS SqlResultCollector
    PRIVATE _pending AS INT
    PRIVATE _comparer AS SqlSelectResultRowComparer

    PRIVATE METHOD SortIfNeeded(orderBy AS IList<FoxOrderByItem>, count AS INT) AS VOID
        IF count < 2
            RETURN
        ENDIF
        SELF:_comparer ??= SqlSelectResultRowComparer{orderBy}
        VAR rows := SELF:OrderedRows
        FOR VAR i := 1 TO count - 1
            IF SELF:_comparer:Compare(rows[i - 1], rows[i]) > 0
                rows:Order(SELF:_comparer, count)
                EXIT
            ENDIF
        NEXT
        RETURN

    // Reuse the same row slots across groups. A null result streams directly.
    PRIVATE METHOD PrepareTieRow(state AS SqlSelectExecutionState, source AS ISqlOrderedAccess) AS SqlSelectResultRow
        VAR key := source:Key()
        VAR rows := SELF:OrderedRows
        IF SELF:_pending > 0 .AND. !SqlKeySemantics.SameIndexGroup(rows[0]:SortValues[1], key)
            SELF:FlushTies(state)
        ENDIF
        // With no original order, CDX need not preserve RecNo order for NULLs or signed zeros.
        IF !source:ReverseTies .AND. !SqlKeySemantics.IsMinimumDate(key) .AND. ;
           (!source:TemporaryOrder .OR. (!key:IsNull .AND. !(key:IsFloat .AND. (REAL8)key == 0)))
            RETURN NULL
        ENDIF
        IF SELF:_pending == rows:Count
            rows:Add(SqlSelectResultRow{USUAL[]{state:OutputPlan:Projections:Count}, USUAL[]{1}, 0})
            source:Buffered(rows:Count, key)
        ENDIF
        VAR row := rows[SELF:_pending]
        row:SortValues[1] := key
        row:Sequence := source:Sequence
        SELF:_pending++
        RETURN row

    INTERNAL METHOD FlushTies(state AS SqlSelectExecutionState) AS VOID
        SELF:SortIfNeeded(state:SelectContext:OrderByClause, SELF:_pending)
        SELF:WriteOrderedRows(state:OutputPlan:Writer, SELF:_pending)
        SELF:_pending := 0
        RETURN
END CLASS

END NAMESPACE
